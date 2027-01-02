use dir_test::{Fixture, dir_test};
use fe_fmt::{Config, format_str};
use parser::{RecoveryMode, SyntaxKind, SyntaxNode, parse_source_file};
use test_utils::snap_test;

#[dir_test(
    dir: "$CARGO_MANIFEST_DIR/tests/fixtures",
    glob: "*.fe"
)]
fn format_snap(fixture: Fixture<&str>) {
    let config = Config {
        uses_new_line: fixture.content().lines().next() == Some("// fmt: uses_new_line = true"),
        ..Config::default()
    };
    let output = match format_str(fixture.content(), &config) {
        Ok(formatted) => formatted,
        Err(err) => format!("FORMAT ERROR: {err:?}"),
    };

    snap_test!(output, fixture.path());
}

#[test]
fn nested_callable_family_comments_format_in_one_pass() {
    let source = r#"
type Simple = Fam<trait Fn(u8) -> _>
type F = Fam<trait Fn(Fam<trait FnMut(u8, // inner argument
    u16) -> _>, // outer argument
    bool) -> // return type
    Fam<trait Fn(u256, // return argument
    address) -> bool>>
"#;
    let config = Config::default();
    let formatted = format_str(source, &config).expect("format should succeed");
    let second = format_str(&formatted, &config).expect("reformat should succeed");
    assert_eq!(formatted, second);
    for output in [&formatted, &second] {
        for comment in [
            "// inner argument",
            "// outer argument",
            "// return type",
            "// return argument",
        ] {
            assert_eq!(output.matches(comment).count(), 1, "{output}");
        }
        assert!(output.contains("Fn(u8) -> _"), "{output}");
        let (_, errors) = parse_source_file(output, RecoveryMode::NoRecover);
        assert!(errors.is_empty(), "{errors:#?}\n{output}");
    }
}

#[test]
fn trailing_comments_on_items_format_in_one_pass() {
    let config = Config::default();
    for source in [
        include_str!("fixtures/trailing_comments_on_items.fe"),
        include_str!("fixtures/long_trailing_comments_on_items.fe"),
        include_str!("fixtures/comment_after_inner_attribute.fe"),
    ] {
        let formatted = format_str(source, &config).expect("format should succeed");
        let second = format_str(&formatted, &config).expect("reformat should succeed");
        assert_eq!(formatted, second);
    }
}

#[test]
fn comment_after_only_an_inner_attribute_is_not_a_trailing_comment() {
    let formatted =
        format_str("#![cold]\n// own line\n", &Config::default()).expect("format should succeed");
    assert!(formatted.contains("\n// own line"), "{formatted:?}");
}

#[test]
fn comments_between_methods_format_in_one_pass() {
    let config = Config::default();
    for modifier in ["pub ", "unsafe ", "pub unsafe "] {
        for newlines in [1, 2, 4] {
            for comment in ["", "    // Clear state.\n    // Avoid another callback.\n"] {
                let separator = "\n".repeat(newlines);
                let source = format!(
                    "impl Notifications {{\n    {modifier}fn unsubscribe(self) uses (log: mut Log) {{\n        log.emit(0)\n    }}{separator}{comment}    {modifier}fn detach(self) uses (log: mut Log) {{\n        log.emit(1)\n    }}\n}}\n"
                );
                let formatted = format_str(&source, &config).expect("format should succeed");
                assert_eq!(
                    formatted,
                    format_str(&formatted, &config).expect("reformat should succeed"),
                    "{source}",
                );
                let separator = "\n".repeat(newlines.min(2));
                assert!(
                    formatted.contains(&format!("}}{separator}{comment}    {modifier}fn detach")),
                    "{formatted}",
                );
                assert!(formatted.starts_with("impl Notifications {\n    "));
            }
        }
    }
}

#[test]
fn ambiguous_binary_operators_break_after_the_operator() {
    let source = r#"
fn calculate() {
    let product = very_long_left_side_expression_name * very_long_right_side_expression_name_that_is_even_longer
    let difference = very_long_left_side_expression_name - very_long_right_side_expression_name_that_is_even_longer
}
"#;
    let formatted = format_str(source, &Config::default()).expect("format should succeed");

    assert!(
        formatted.contains("very_long_left_side_expression_name *\n"),
        "{formatted}",
    );
    assert!(
        formatted.contains("very_long_left_side_expression_name -\n"),
        "{formatted}",
    );

    let (green, errors) = parse_source_file(&formatted, RecoveryMode::NoRecover);
    assert!(errors.is_empty(), "{errors:#?}\n{formatted}");

    let syntax = SyntaxNode::new_root(green);
    assert_eq!(
        syntax
            .descendants()
            .filter(|node| node.kind() == SyntaxKind::BinExpr)
            .count(),
        2,
        "{syntax:#?}",
    );
    assert!(
        syntax
            .descendants()
            .all(|node| node.kind() != SyntaxKind::UnExpr),
        "{syntax:#?}",
    );
}

#[test]
fn nested_dereferences_remain_lexically_separate() {
    let source = r#"
fn load(pointer: **u256) -> u256 {
    * *pointer
}
"#;
    let formatted = format_str(source, &Config::default()).expect("format should succeed");

    assert!(formatted.contains("* *pointer"), "{formatted}");
    assert_eq!(
        format_str(&formatted, &Config::default()).expect("reformat should succeed"),
        formatted,
    );

    let (green, errors) = parse_source_file(&formatted, RecoveryMode::NoRecover);
    assert!(errors.is_empty(), "{errors:#?}\n{formatted}");

    let syntax = SyntaxNode::new_root(green);
    assert_eq!(
        syntax
            .descendants()
            .filter(|node| node.kind() == SyntaxKind::UnExpr)
            .count(),
        2,
        "{syntax:#?}",
    );
}

#[test]
fn bare_qualified_first_generic_arguments_do_not_become_shifts() {
    let source = r#"
fn wrap(_ x: Wrapped< <T as Model>>, _ y: Wrapped< <T as Model>::Point>) {
    let w = make< <T as Model>>(x)
}
"#;
    let formatted = format_str(source, &Config::default()).expect("format should succeed");

    assert!(formatted.contains("Wrapped< <T as Model> >"), "{formatted}");
    assert!(formatted.contains("make< <T as Model> >(x)"), "{formatted}");
    assert!(
        formatted.contains("Wrapped<<T as Model>::Point>"),
        "{formatted}"
    );
    assert_eq!(
        format_str(&formatted, &Config::default()).expect("reformat should succeed"),
        formatted,
    );

    let (green, errors) = parse_source_file(&formatted, RecoveryMode::NoRecover);
    assert!(errors.is_empty(), "{errors:#?}\n{formatted}");

    let syntax = SyntaxNode::new_root(green);
    assert_eq!(
        syntax
            .descendants()
            .filter(|node| node.kind() == SyntaxKind::GenericArgList)
            .filter(|node| node
                .parent()
                .is_some_and(|parent| parent.kind() == SyntaxKind::PathSegment))
            .count(),
        3,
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
fn const_where_predicates_survive_formatting_in_source_order() {
    fn predicates(source: &str) -> Vec<(SyntaxKind, String)> {
        let (green, errors) = parse_source_file(source, RecoveryMode::NoRecover);
        assert!(errors.is_empty(), "{errors:?}\n{source}");
        SyntaxNode::new_root(green)
            .descendants()
            .filter(|node| {
                matches!(
                    node.kind(),
                    SyntaxKind::WherePredicate | SyntaxKind::WhereConstPredicate
                )
            })
            .map(|node| {
                (
                    node.kind(),
                    node.descendants_with_tokens()
                        .filter_map(|element| element.into_token())
                        .filter(|token| {
                            !matches!(token.kind(), SyntaxKind::WhiteSpace | SyntaxKind::Newline)
                        })
                        .map(|token| token.text().to_string())
                        .collect::<Vec<_>>()
                        .join(" "),
                )
            })
            .collect()
    }
    let path = std::path::Path::new(env!("CARGO_MANIFEST_DIR"))
        .join("tests/fixtures/const_where_predicates.fe");
    let source = std::fs::read_to_string(path)
        .expect("fixture should be readable")
        .replace("\r\n", "\n");
    let formatted = format_str(&source, &Config::default()).unwrap();
    assert_eq!(predicates(&source), predicates(&formatted), "{formatted}");
    assert_eq!(
        formatted,
        format_str(&formatted, &Config::default()).unwrap()
    );
    assert!(formatted.contains("// keep this condition"), "{formatted}");
}

/// Inner attributes of a module and attributes on `for` loops are kept, and
/// a multiline string argument keeps its whitespace. This source is inline
/// rather than a fixture because the tree-sitter grammar, which parses every
/// formatter fixture, does not accept these attribute positions yet.
#[test]
fn inner_and_loop_attributes_survive_formatting() {
    let source = r#"mod inner {
    #![arithmetic(unchecked)]

    pub(ingot) fn sum() -> u256 {
        var total: u256 = 0
        #[unroll]
        for i in 0..4 {
            total += i
        }
        total
    }
}

fn commented_loop() {
    // comment before the loop
    #[unroll]
    for i in 0..2 { // trailing comment
        let _ = i
    }
}

mod strings {
    #![example(text = "first
  second

    third")]
    #![other]

    fn looped() {
        #[example(text = "one
   two")]
        for i in 0..2 {
            let _ = i
        }
    }
}
"#;
    let expected = r#"mod inner {
    #![arithmetic(unchecked)]
    pub(ingot) fn sum() -> u256 {
        var total: u256 = 0
        #[unroll]
        for i in 0 .. 4 {
            total += i
        }
        total
    }
}

fn commented_loop() {
    // comment before the loop
    #[unroll]
    for i in 0 .. 2 {
        // trailing comment
        let _ = i
    }
}

mod strings {
    #![example(text = "first
  second

    third")]
    #![other]
    fn looped() {
        #[example(text = "one
   two")]
        for i in 0 .. 2 {
            let _ = i
        }
    }
}
"#;
    let formatted = format_str(source, &Config::default()).expect("format should succeed");
    assert_eq!(formatted.trim_end(), expected.trim_end());
    let reformatted = format_str(&formatted, &Config::default()).expect("reformat should succeed");
    assert_eq!(reformatted, formatted, "formatting is not stable");
}

#[test]
fn trailing_comment_stays_on_its_list_element_line() {
    let source = "fn g() -> u256 {\n    f(\n        1, // one\n        2, // two\n    )\n}\n";
    let config = Config::default();
    let formatted = format_str(source, &config).expect("format should succeed");

    assert_eq!(formatted, source);
    assert_eq!(
        formatted,
        format_str(&formatted, &config).expect("reformat should succeed"),
    );
}

/// The parser reads a record initializer's `{` only when it is on the path's
/// line, so the formatter must keep it there, however long the path or the
/// field list is.
#[test]
fn record_initializer_brace_stays_on_the_paths_line() {
    let config = Config::default();
    let sources = [
        "fn f() {\n    let p = Point {\n        x: 1,\n        y: 2,\n    }\n}\n",
        "fn f() {\n    let p = some_module::another_module::VeryLongStructNameForTheFormatter { first_field: 1, second_field: 2, third_field: 3 }\n}\n",
        "fn f() {\n    let p = Wrapper<VeryLongTypeNameNumberOne, VeryLongTypeNameNumberTwo, VeryLongTypeNameNumberThree, VeryLongTypeNameNumberFour> { a: 1 }\n}\n",
    ];
    for source in sources {
        let formatted = format_str(source, &config).expect("format should succeed");
        let (green, errors) = parse_source_file(&formatted, RecoveryMode::NoRecover);
        assert!(errors.is_empty(), "{errors:#?}\n{formatted}");
        let syntax = SyntaxNode::new_root(green);
        let records: Vec<_> = syntax
            .descendants()
            .filter(|node| node.kind() == SyntaxKind::RecordInitExpr)
            .collect();
        assert_eq!(records.len(), 1, "{formatted}");
        assert_eq!(
            formatted,
            format_str(&formatted, &config).expect("reformat should succeed"),
            "formatting is not stable",
        );
    }
}

#[test]
fn record_initializer_brace_on_a_later_line_is_not_reformatted_as_one() {
    let config = Config::default();
    for source in [
        "fn f() {\n    let p = Point\n    { x: 1, y: 2 }\n}\n",
        "fn f() {\n    let p = Point // note\n    { x: 1 }\n}\n",
    ] {
        let result = format_str(source, &config);
        assert!(
            result.is_err(),
            "the brace is a block, not a record initializer: {result:?}",
        );
    }
}

/// Inside delimiters no statement break separates a path from its brace, but
/// the layout is the same there: the brace stays on the path's line, however
/// much of the surrounding call, array or literal has to be broken.
#[test]
fn record_initializer_brace_stays_on_the_paths_line_in_nested_contexts() {
    let config = Config::default();
    let long_path = "some_module::another_module::VeryLongStructNameForTheFormatter";
    let generic_path = "Wrapper<VeryLongTypeNameNumberOne, VeryLongTypeNameNumberTwo, VeryLongTypeNameNumberThree, VeryLongTypeNameNumberFour>";
    let fields = "first_field: 1, second_field: 2, third_field: 3";
    for path in [long_path, generic_path, "Point"] {
        let literal = format!("{path} {{ {fields} }}");
        let cases = [
            (format!("consume({literal})"), 1),
            (format!("consume(first, p: {literal}, last)"), 1),
            (format!("let a = ({literal})"), 1),
            (format!("let a = ({literal}, 2)"), 1),
            (format!("let a = [{literal}, {literal}]"), 2),
            (format!("let a = b[{literal}]"), 1),
            (format!("return {literal}"), 1),
            (
                format!("let a = Outer {{ inner: {literal}, other: {literal} }}"),
                3,
            ),
        ];
        for (statement, expected) in cases {
            let source = format!("fn f() {{\n    {statement}\n}}\n");
            let formatted = format_str(&source, &config).expect("format should succeed");
            let (green, errors) = parse_source_file(&formatted, RecoveryMode::NoRecover);
            assert!(errors.is_empty(), "{errors:#?}\n{formatted}");
            let records = SyntaxNode::new_root(green)
                .descendants()
                .filter(|node| node.kind() == SyntaxKind::RecordInitExpr)
                .count();
            assert_eq!(records, expected, "{formatted}");
            assert_eq!(
                formatted,
                format_str(&formatted, &config).expect("reformat should succeed"),
                "formatting is not stable:\n{formatted}",
            );
        }
    }
}

#[test]
fn named_kind_bounds_preserve_grouping() {
    let src = "trait Apply<kind K, X: (K), F: (K -> *) -> *> {}";
    let out = format_str(src, &Config::default()).unwrap();
    assert!(out.contains("X: (K)"), "{out}");
    assert!(out.contains("F: (K -> *) -> *"), "{out}");
    assert_eq!(out, format_str(&out, &Config::default()).unwrap());
}

#[test]
fn kind_binders_keep_comments_before_the_name() {
    let config = Config::default();
    for (src, name) in [
        (
            "trait D<kind // shared domain\nK, P: K -> Constraint> {}",
            "K",
        ),
        (
            "fn make() { quote { trait D<kind // shared domain\n${name}> {} } }",
            "${name}",
        ),
    ] {
        let out = format_str(src, &config).unwrap();
        assert_eq!(out.matches("// shared domain").count(), 1, "{out}");
        assert!(
            out.split_once("// shared domain")
                .unwrap()
                .1
                .trim_start()
                .starts_with(name),
            "{out}"
        );
        let (_, errors) = parse_source_file(&out, RecoveryMode::Recover);
        assert!(errors.is_empty(), "{out}\n{errors:?}");
        assert_eq!(out, format_str(&out, &config).unwrap());
    }
}

#[test]
fn quote_hole_attr_arg_value_round_trips() {
    let config = Config::default();
    let src = "fn make() {\n    quote {\n        #[cfg(target = ${t})]\n        pub fn f() {}\n    }\n}\n";
    let out = format_str(src, &config).unwrap();
    assert!(out.contains("#[cfg(target = ${t})]"), "{out}");
    let (_, errors) = parse_source_file(&out, RecoveryMode::Recover);
    assert!(errors.is_empty(), "{out}\n{errors:?}");
    assert_eq!(out, format_str(&out, &config).unwrap());
}

#[test]
fn mod_expr_generate_formats_and_roundtrips() {
    let config = Config::default();
    let cases = [
        (
            "pub  mod   inline=make_items() // trailing\n",
            "pub mod inline = make_items() // trailing\n",
        ),
        (
            "pub mod block = {\nlet x = 1\nquote { pub const A: u256 = ${x} }\n}\n",
            "pub mod block = {\n    let x = 1\n    quote {\n        pub const A: u256 = ${x}\n    }\n}\n",
        ),
        (
            "pub mod commented = // note\n    make_items()\n",
            "pub mod commented = // note\nmake_items()\n",
        ),
    ];
    for (src, expected) in cases {
        let out = format_str(src, &config).expect("format should succeed");
        assert_eq!(out, expected, "source:\n{src}");
        let second = format_str(&out, &config).expect("reformat should succeed");
        assert_eq!(out, second, "not idempotent:\n{out}");
        let (_, errors) = parse_source_file(&out, RecoveryMode::NoRecover);
        assert!(errors.is_empty(), "{errors:#?}\n{out}");
    }
}

#[test]
fn import_attr_on_extern_blocks_formats_idempotently() {
    let config = Config::default();
    let cases = [
        (
            "#[import(module=\"Canvas2D\")]\nextern {\n#[import(name=\"fillRect\")]\npub fn fill_rect(_ ctx:u32)\npub fn release(_ ctx:u32)\n}\n",
            "#[import(module = \"Canvas2D\")]\nextern {\n    #[import(name = \"fillRect\")]\n    pub fn fill_rect(_ ctx: u32)\n    pub fn release(_ ctx: u32)\n}\n",
        ),
        (
            "#[import(module = \"Empty\")]\nextern {  }\n",
            "#[import(module = \"Empty\")]\nextern {}\n",
        ),
        (
            "fn make() {\n    quote {\n        #[import(module=${m})]\n        extern {\n            #[import(name=${n})]\n            pub fn f(_ x: u32)\n        }\n    }\n}\n",
            "fn make() {\n    quote {\n        #[import(module = ${m})]\n        extern {\n            #[import(name = ${n})]\n            pub fn f(_ x: u32)\n        }\n    }\n}\n",
        ),
    ];
    for (src, expected) in cases {
        let out = format_str(src, &config).expect("format should succeed");
        assert_eq!(out, expected, "source:\n{src}");
        let second = format_str(&out, &config).expect("reformat should succeed");
        assert_eq!(out, second, "not idempotent:\n{out}");
        let (_, errors) = parse_source_file(&out, RecoveryMode::NoRecover);
        assert!(errors.is_empty(), "{errors:#?}\n{out}");
    }
}
