use fe_parser::{
    RecoveryMode, SyntaxKind, SyntaxNode,
    ast::{self, prelude::AstNode},
    parse_source_file,
};

fn parse_ok(src: &str) -> SyntaxNode {
    let (green, errors) = parse_source_file(src, RecoveryMode::Recover);
    assert!(
        errors.is_empty(),
        "expected no parse errors for:\n{src}\ngot: {errors:?}"
    );
    SyntaxNode::new_root(green)
}

fn has_kind(node: &fe_parser::SyntaxNode, kind: SyntaxKind) -> bool {
    node.descendants().any(|n| n.kind() == kind)
}

#[test]
fn quote_unmarked_and_category_heads_parse() {
    let src = r#"
fn f() {
    let _empty = quote {}
    let _expr = quote { 1 + ${x} }
    let _item = quote {
        pub struct ${name} {
            pub ${field_name}: ${ty},
            ${..more_fields}
        }
        pub fn ${fn_name}(${..params}) -> ${ret_ty} uses (${..effs}) {
            ${..stmts}
            ${tail}
        }
    }
    let _where = quote { where T: Copy, ${..preds} }
    let _ty = quote type { u256, ${t}, ${..ts} }
    let _params = quote params { _ a: u8, ${..rest} }
    let _fields = quote fields { pub x: u256, ${..rest} }
    let _pat_fields = quote pat_fields { x: a, ${..rest} }
    let _variants = quote variants { A, B(u8), ${..rest} }
    let _msg_variants = quote msg_variants {
        #[selector = 1]
        Ping -> u8,
        ${..rest}
    }
    let _recv_arms = quote recv_arms {
        Ping -> u8 { 1 }
        ${..rest}
    }
    let _stmts = quote stmts { let a = 1 }
    let _uses = quote uses { mut S, ${..rest} }
}
"#;
    let root = parse_ok(src);
    assert!(has_kind(&root, SyntaxKind::QuoteExpr));
    assert!(has_kind(&root, SyntaxKind::QuoteItemList));
    assert!(has_kind(&root, SyntaxKind::QuoteWhere));
    assert!(has_kind(&root, SyntaxKind::QuoteTypeList));
    assert!(has_kind(&root, SyntaxKind::QuoteStmtList));
    assert!(has_kind(&root, SyntaxKind::QuoteHoleExpr));
    assert!(has_kind(&root, SyntaxKind::QuoteHoleType));
    assert!(has_kind(&root, SyntaxKind::QuoteHole));
}

#[test]
fn quote_reserved_in_expr_position_while_ident_remains_valid() {
    // `let quote = 1` and `fn quote()` remain valid identifiers.
    let ident_src = r#"
fn quote() -> u256 {
    let quote: u256 = 1
    quote + 2
}
"#;
    let ident_root = parse_ok(ident_src);
    assert!(!has_kind(&ident_root, SyntaxKind::QuoteExpr));

    // `quote { 42 }` in expression position is reserved as a quotation with zero parse errors.
    let ok_node = parse_ok("fn f() { let _ = quote { 42 } }");
    assert!(has_kind(&ok_node, SyntaxKind::QuoteExpr));
    assert!(!has_kind(&ok_node, SyntaxKind::RecordInitExpr));

    // `quote { x: 42 }` is also reserved as a quotation (not a record literal),
    // so `x: 42` is parsed inside `QuoteExpr` rather than `RecordInitExpr`.
    let (green, errors) =
        parse_source_file("fn f() { let _ = quote { x: 42 } }", RecoveryMode::Recover);
    let node = SyntaxNode::new_root(green);
    assert!(has_kind(&node, SyntaxKind::QuoteExpr));
    assert!(!has_kind(&node, SyntaxKind::RecordInitExpr));
    assert!(
        !errors.is_empty(),
        "record-init syntax inside `quote {{ x: 42 }}` should not parse as a record literal"
    );
}

#[test]
fn nested_quote_reports_error() {
    let (_node, errors) = parse_source_file(
        "fn f() { let _ = quote { quote { 1 } } }",
        RecoveryMode::Recover,
    );
    assert!(
        !errors.is_empty(),
        "expected nested quote to produce a parse error"
    );
}

#[test]
fn spread_splices_parse_in_calls_tuples_and_arrays() {
    let src = r#"
fn f() {
    let _ = quote {
        foo(1, ${..args})
    }
    let _ = quote {
        (1, ${..elems})
    }
    let _ = quote {
        [1, ${..elems}]
    }
    let _ = quote type {
        (u8, ${..tys})
    }
    let _ = quote type {
        Foo<u8, ${..tys}>
    }
}
"#;
    let root = parse_ok(src);
    let holes: Vec<_> = root
        .descendants()
        .filter_map(ast::QuoteHoleExpr::cast)
        .filter(ast::QuoteHoleExpr::is_spread)
        .collect();
    assert_eq!(holes.len(), 3);
    let ty_holes: Vec<_> = root
        .descendants()
        .filter_map(ast::QuoteHoleType::cast)
        .filter(ast::QuoteHoleType::is_spread)
        .collect();
    assert_eq!(ty_holes.len(), 2);
}

#[test]
fn derive_impl_with_provider_parses_and_rejects_body() {
    let ok_src = r#"
impl Tr for S with (MyDerive)
impl<T> Tr for Box<T> where T: Copy with (dep::MyDerive<u256>)
impl<T> Tr for Box<T> with (dep::MyDerive) where T: Copy
fn f() {
    with (x = 1) {
        let _ = x
    }
}
"#;
    let root = parse_ok(ok_src);
    let providers: Vec<_> = root
        .descendants()
        .filter_map(ast::WithProvider::cast)
        .collect();
    assert_eq!(providers.len(), 3);

    let (_green, errors) =
        parse_source_file("impl Tr for S with (MyDerive) {}", RecoveryMode::Recover);
    assert!(
        !errors.is_empty(),
        "derived impl with trailing body should report a parse error"
    );
}

#[test]
fn mod_with_provider_parses_and_rejects_body_or_where() {
    let ok_src = r#"
pub mod generated with (MyGen)
mod nested with (dep::Gen<u256>)
mod with {
    pub fn keep() {}
}
"#;
    let root = parse_ok(ok_src);
    let providers: Vec<_> = root
        .descendants()
        .filter_map(ast::WithProvider::cast)
        .collect();
    assert_eq!(providers.len(), 2);

    let (_green, errors) = parse_source_file("mod bad with (MyGen) {}", RecoveryMode::Recover);
    assert!(
        !errors.is_empty(),
        "generated mod with trailing body should report a parse error"
    );

    let (_green, errors) =
        parse_source_file("mod bad with (MyGen) where T: Copy", RecoveryMode::Recover);
    assert!(
        !errors.is_empty(),
        "generated mod with trailing where clause should report a parse error"
    );

    let (_green, errors) =
        parse_source_file("mod bad where T: Copy with (MyGen)", RecoveryMode::Recover);
    assert!(
        !errors.is_empty(),
        "generated mod with leading where clause should report a parse error"
    );
}

#[test]
fn mod_expr_generate_parses_and_rejects_malformed_combinations() {
    let ok_src = r#"
pub mod inline = quote { pub const X: u256 = 1 }
mod block = {
    let v = 2
    quote { pub const Y: u256 = ${v} }
}
#[cfg(target = "wasm")]
pub mod gated = make_items()
"#;
    let root = parse_ok(ok_src);
    let mods: Vec<_> = root.descendants().filter_map(ast::Mod::cast).collect();
    assert_eq!(mods.len(), 3);
    assert!(mods.iter().all(|m| m.generate_expr().is_some()));
    assert!(mods.iter().all(|m| m.generate_provider().is_none()));
    assert!(mods.iter().all(|m| m.items().is_none()));

    for (label, bad_src) in [
        ("with_and_eq", "mod bad with (MyGen) = make_items()"),
        ("eq_and_with", "mod bad = make_items() with (MyGen)"),
        ("eq_and_where", "mod bad = make_items() where T: Copy"),
        ("eq_and_body", "mod bad = make_items() {}"),
    ] {
        let (_green, errors) = parse_source_file(bad_src, RecoveryMode::Recover);
        assert!(
            !errors.is_empty(),
            "case `{label}` should report a parse error: {bad_src}"
        );
    }

    let next_line_with = r#"
fn host() -> u256 {
    mod m = quote { pub const X: u256 = 1 }
    with (u256 = 1) { m::X }
}
"#;
    let root = parse_ok(next_line_with);
    let local_mods: Vec<_> = root.descendants().filter_map(ast::Mod::cast).collect();
    assert_eq!(local_mods.len(), 1);
    assert!(local_mods[0].generate_expr().is_some());
    assert!(local_mods[0].generate_provider().is_none());
    assert_eq!(
        root.descendants()
            .filter(|n| n.kind() == SyntaxKind::WithExpr)
            .count(),
        1
    );
}

#[test]
fn nested_splice_pattern_is_outside_quotation() {
    let (_, errors) = parse_source_file(
        "fn f() { let _ = quote { ${match x { ${p} => 1, _ => 2 }} } }",
        RecoveryMode::Recover,
    );
    assert!(!errors.is_empty(), "nested splice accepted");
}

#[test]
fn leading_arm_spread() {
    let root = parse_ok("fn f() { let _ = quote { ${..previous}, _ => 0 } }");
    assert!(has_kind(&root, SyntaxKind::MatchArmList));
}

#[test]
fn scalar_splice_after_import() {
    let root = parse_ok("fn f() { let _ = quote { use ingot::helpers::f\n ${value} } }");
    assert_eq!(
        root.descendants()
            .filter(|n| n.kind() == SyntaxKind::BlockExpr)
            .count(),
        2
    );
}

#[test]
fn import_attr_parses_on_extern_blocks_and_fns() {
    let src = r#"
#[import(module = "Canvas2D")]
extern {
    #[import(name = "fillRect")]
    pub fn fill_rect(_ ctx: u32, _ x: u32)
    pub fn release(_ ctx: u32)
}

#[import(module = "Empty")]
extern {}

fn make() {
    let _ = quote {
        #[import(module = ${mod_name})]
        extern {
            #[import(name = ${fn_name})]
            pub fn call(_ x: u32)
        }
    }
}
"#;
    let root = parse_ok(src);
    assert_eq!(
        root.descendants()
            .filter(|n| n.kind() == SyntaxKind::Extern)
            .count(),
        3
    );
    assert!(has_kind(&root, SyntaxKind::Attr));
    assert!(has_kind(&root, SyntaxKind::QuoteHoleExpr));
}
