use fe_parser::{
    NodeOrToken, RecoveryMode, SyntaxKind, SyntaxNode, TextRange, TextSize,
    ast::{Lit, LitKind, prelude::AstNode},
    parse_source_file,
};

fn byte_string_values(root: &SyntaxNode) -> Vec<Result<Vec<u8>, &'static str>> {
    root.descendants()
        .filter_map(Lit::cast)
        .filter_map(|lit| match lit.kind() {
            LitKind::ByteString(byte_str) => Some(byte_str.value().map_err(|(msg, _)| msg)),
            _ => None,
        })
        .collect()
}

fn normalize_range_for_b_prefix(range: TextRange, lit_start: usize) -> TextRange {
    let lit_start = TextSize::try_from(lit_start).expect("offset fits TextSize");
    let one = TextSize::from(1);
    let adjust = |pos: TextSize| if pos > lit_start { pos - one } else { pos };
    TextRange::new(adjust(range.start()), adjust(range.end()))
}

#[test]
fn byte_string_literals_decode_characters_and_escapes() {
    let source = r#"fn byte_strings() {
    let empty = b""
    let ascii = b"hello 0123 ~!"
    let escapes = b"\"\\\n\r\t\0\'\x00\x7f\xff\xaB"
    let literal_backslash = b"\\n"
    let multiline = b"first
second"
}"#;
    let (green, errors) = parse_source_file(source, RecoveryMode::Recover);
    assert!(errors.is_empty(), "{errors:?}");
    let root = SyntaxNode::new_root(green);
    assert_eq!(root.to_string(), source);
    let expected: &[&[u8]] = &[
        b"",
        b"hello 0123 ~!",
        b"\"\\\n\r\t\0'\x00\x7f\xff\xab",
        b"\\n",
        b"first\nsecond",
    ];
    let expected: Vec<Result<Vec<u8>, &'static str>> =
        expected.iter().map(|bytes| Ok(bytes.to_vec())).collect();
    assert_eq!(byte_string_values(&root), expected);
}

#[test]
fn invalid_byte_string_literals_report_their_spans_once() {
    for (literal, message, span) in [
        (
            "b\"é\"",
            "non-ASCII character in byte string literal; use a `\\x` escape",
            "é",
        ),
        (
            "b\"a🦀b\"",
            "non-ASCII character in byte string literal; use a `\\x` escape",
            "🦀",
        ),
        (r#"b"\q""#, "invalid byte escape", r"\q"),
        (r#"b"\u{41}""#, "invalid byte escape", r"\u"),
        (r#"b"\é""#, "invalid byte escape", r"\é"),
        (r#"b"ab\x""#, "invalid byte escape", r"\x"),
        (r#"b"ab\x4""#, "invalid byte escape", r"\x4"),
        (r#"b"ab\xg0z""#, "invalid byte escape", r"\xg0"),
        (r#"b"ab\x+f""#, "invalid byte escape", r"\x+f"),
        ("b\"a\\\nb\"", "invalid byte escape", "\\\n"),
    ] {
        let source = format!("fn f() {{ let bad = {literal}\nlet good = b\"ok\" }}");
        for recovery in [RecoveryMode::Recover, RecoveryMode::NoRecover] {
            let (green, errors) = parse_source_file(&source, recovery);
            assert_eq!(errors.len(), 1, "{source} ({recovery:?}): {errors:?}");
            assert_eq!(errors[0].msg(), message, "{source}");
            let range = errors[0].range();
            assert_eq!(
                &source[usize::from(range.start())..usize::from(range.end())],
                span,
                "{source}"
            );
            let root = SyntaxNode::new_root(green);
            assert_eq!(root.to_string(), source);
            assert_eq!(
                byte_string_values(&root),
                vec![Err(message), Ok(b"ok".to_vec())]
            );
        }
    }
}

#[test]
fn unterminated_byte_string_literals_report_their_spans_once() {
    for literal in [
        r#"b""#,
        r#"b"abc"#,
        r#"b"abc\"#,
        r#"b"abc\""#,
        r#"b"abc\x4"#,
    ] {
        let source = format!("fn f() {{ let bad = {literal}");
        for recovery in [RecoveryMode::Recover, RecoveryMode::NoRecover] {
            let (green, errors) = parse_source_file(&source, recovery);
            let root = SyntaxNode::new_root(green);
            assert_eq!(root.to_string(), source);
            let unterminated: Vec<_> = errors
                .iter()
                .filter(|err| err.msg() == "unterminated byte string literal")
                .collect();
            assert_eq!(unterminated.len(), 1, "{source} ({recovery:?}): {errors:?}");
            let range = unterminated[0].range();
            assert_eq!(
                &source[usize::from(range.start())..usize::from(range.end())],
                literal,
                "{source}"
            );
            assert_eq!(
                byte_string_values(&root),
                vec![Err("unterminated byte string literal")]
            );
        }
    }
}

/// Rule L: lexical faults belong to the token and are reported exactly once at
/// the token's span regardless of syntactic position or recovery mode.
#[test]
fn lexical_faults_report_once_in_any_position_and_after_dry_runs() {
    for (source, expected_span) in [
        // Positions highlighted in Rule L (including unlisted non-expression positions)
        ("use b\"abc", "b\"abc"),
        (
            "use b\"abc\nfn bad() -> u256 { true }",
            "b\"abc\nfn bad() -> u256 { true }",
        ),
        ("contract C { recv M { b\"abc", "b\"abc"),
        ("#[b\"abc", "b\"abc"),
        ("#![b\"abc", "b\"abc"),
        ("#[unsafe(b\"abc", "b\"abc"),
        ("struct S { b\"abc", "b\"abc"),
        ("b\"abc", "b\"abc"),
        // Expression, pattern, attribute, generic, const, type, and dry-run positions
        ("fn f() { let _ = b\"abc", "b\"abc"),
        ("fn f(a: u8) { let _ = a < b\"abc", "b\"abc"),
        ("fn f(_ x: [u8; 3]) { match x { b\"abc", "b\"abc"),
        (
            "#[example(k = b\"unterm\nfn after() {}",
            "b\"unterm\nfn after() {}",
        ),
        ("#[selector = b\"abc", "b\"abc"),
        ("#[slot(b\"abc", "b\"abc"),
        ("type A = W<b\"abc", "b\"abc"),
        ("type A = Tr<Out = b\"abc", "b\"abc"),
        ("type A = W<{ b\"abc", "b\"abc"),
        ("struct W<const N: usize = b\"abc", "b\"abc"),
        ("type A = [u8; b\"abc", "b\"abc"),
        ("fn f(_ x: b\"abc", "b\"abc"),
        (
            "trait Tr { type Out }\ntype A = <b\"abc as Tr>::Out",
            "b\"abc as Tr>::Out",
        ),
        ("fn f<T: b\"abc", "b\"abc"),
        ("trait Sub: b\"abc", "b\"abc"),
        ("fn f<T>() where T: b\"abc", "b\"abc"),
        ("fn f(x: u8) { let _ = x.b\"abc", "b\"abc"),
        ("contract C { recv b\"abc", "b\"abc"),
        ("impl b\"abc", "b\"abc"),
        ("use a::foo as b\"abc", "b\"abc"),
    ] {
        for recovery in [RecoveryMode::Recover, RecoveryMode::NoRecover] {
            let (_, errors) = parse_source_file(source, recovery);
            let unterminated: Vec<_> = errors
                .iter()
                .filter(|err| err.msg() == "unterminated byte string literal")
                .collect();
            assert_eq!(unterminated.len(), 1, "{source} ({recovery:?}): {errors:?}");
            let range = unterminated[0].range();
            assert_eq!(
                &source[usize::from(range.start())..usize::from(range.end())],
                expected_span,
                "{source} ({recovery:?})"
            );
        }
    }

    // Bad escape and non-ASCII reported once anywhere, including after rolled-back dry runs.
    for source in [
        r#"fn f() { let _ = b"\q" }"#,
        r#"fn f(a: u8) { let _ = a < b"\q" }"#,
        r#"fn f() { let _ = with (b"\q") }"#,
        r#"fn f(_ x: [u8; 3]) { match x { b"\q" => {}, _ => {} } }"#,
        "#[example(value = b\"\\q\")]\nfn f() {}",
        "contract C {\n    #[example(value = b\"\\q\")]\n    mut x: u256\n}",
        r#"use b"\q""#,
        r#"contract C { recv M { b"\q" {} } }"#,
        "#[b\"\\q\"]\nfn f() {}",
        r#"struct S { b"\q": u8 }"#,
        r#"fn f(_ x: b"\q") {}"#,
        r#"b"\q""#,
    ] {
        for recovery in [RecoveryMode::Recover, RecoveryMode::NoRecover] {
            let (_, errors) = parse_source_file(source, recovery);
            let bad_escapes: Vec<_> = errors
                .iter()
                .filter(|err| err.msg() == "invalid byte escape")
                .collect();
            assert_eq!(bad_escapes.len(), 1, "{source} ({recovery:?}): {errors:?}");
            let range = bad_escapes[0].range();
            assert_eq!(
                &source[usize::from(range.start())..usize::from(range.end())],
                r"\q",
                "{source} ({recovery:?})"
            );
        }
    }

    // Non-ASCII character reported once anywhere.
    for source in [
        "fn f() { let _ = b\"é\" }",
        "use b\"é\"",
        "#[example(k = b\"é\")]\nfn f() {}",
        "struct S { b\"é\": u8 }",
        "b\"é\"",
    ] {
        for recovery in [RecoveryMode::Recover, RecoveryMode::NoRecover] {
            let (_, errors) = parse_source_file(source, recovery);
            let non_ascii: Vec<_> = errors
                .iter()
                .filter(|err| {
                    err.msg() == "non-ASCII character in byte string literal; use a `\\x` escape"
                })
                .collect();
            assert_eq!(non_ascii.len(), 1, "{source} ({recovery:?}): {errors:?}");
            let range = non_ascii[0].range();
            assert_eq!(
                &source[usize::from(range.start())..usize::from(range.end())],
                "é",
                "{source} ({recovery:?})"
            );
        }
    }

    // Disallowed-attribute dry run (`is_init_or_recv_attr`) rolls back cleanly.
    let attr_dry_run = "contract C {\n    #[example(k = b\"abc\")]\n    mut x: u256\n}";
    for recovery in [RecoveryMode::Recover, RecoveryMode::NoRecover] {
        let (_, errors) = parse_source_file(attr_dry_run, recovery);
        assert_eq!(errors.len(), 1, "{attr_dry_run} ({recovery:?}): {errors:?}");
        assert_eq!(
            errors[0].msg(),
            "byte string literals are not allowed as attribute values"
        );
    }
}

/// Rule P: non-expression literal positions (patterns and key-value attribute
/// values) refuse byte strings via the shared helper; every other position
/// matches ordinary `"abc"` apart from the 1-byte `b` prefix.
#[test]
fn position_table_follows_string_literal_or_refuses_non_expr_literal() {
    // Part 1: the two grammatical non-expression literal positions (callers of `LitScope`).
    for (template, expected_msg) in [
        (
            "fn f(_ x: [u8; 3]) -> u8 {\n    match x {\n        $LIT => 1\n        _ => 2\n    }\n}\nfn following() { let good = b\"ok\" }",
            "byte string literals are not allowed in patterns",
        ),
        (
            "fn f(_ x: [u8; 3]) {\n    let $LIT = x\n    let good = b\"ok\"\n}",
            "byte string literals are not allowed in patterns",
        ),
        (
            "#[example(k = $LIT)]\nfn f() { let good = b\"ok\" }",
            "byte string literals are not allowed as attribute values",
        ),
    ] {
        let str_src = template.replace("$LIT", "\"abc\"");
        let bstr_src = template.replace("$LIT", "b\"abc\"");
        for recovery in [RecoveryMode::Recover, RecoveryMode::NoRecover] {
            let (_, str_errors) = parse_source_file(&str_src, recovery);
            assert!(
                str_errors.is_empty(),
                "expected string literal to parse in {str_src}: {str_errors:?}"
            );

            let (green, bstr_errors) = parse_source_file(&bstr_src, recovery);
            assert_eq!(
                bstr_errors.len(),
                1,
                "{bstr_src} ({recovery:?}): {bstr_errors:?}"
            );
            assert_eq!(bstr_errors[0].msg(), expected_msg, "{bstr_src}");
            let range = bstr_errors[0].range();
            assert_eq!(
                &bstr_src[usize::from(range.start())..usize::from(range.end())],
                "b\"abc\"",
                "{bstr_src}"
            );
            assert_eq!(SyntaxNode::new_root(green).to_string(), bstr_src);
        }
    }

    // Part 2: every expression position and every unexpected-token position from
    // round two's table and review two's B2 list matches `"abc"` identically.
    let parity_cases: &[(&str, &str)] = &[
        // Expression and const-expression positions
        ("expr", "fn f() { let _ = $LIT }"),
        (
            "top_level_attr_expr",
            "msg M {\n    #[selector = $LIT]\n    Foo,\n}",
        ),
        (
            "positional_attr_arg",
            "contract C {\n    #[slot($LIT)]\n    mut x: u256\n}",
        ),
        ("generic_arg_type_param", "struct W<T> {}\ntype A = W<$LIT>"),
        (
            "const_arg_bare",
            "struct W<const N: usize> {}\ntype A = W<$LIT>",
        ),
        (
            "const_arg_braced",
            "struct W<const N: usize> {}\ntype A = W<{ $LIT }>",
        ),
        ("const_param_default", "struct W<const N: usize = $LIT> {}"),
        ("array_type_len", "type A = [u8; $LIT]"),
        (
            "comparison_after_gt",
            "fn f(a: u8, b: u8, c: u8) -> (bool, bool) {\n    (a < b, c > $LIT)\n}",
        ),
        // Type positions (unexpected token, matching `"abc"`)
        ("type_param", "fn f(_ x: $LIT) {}"),
        (
            "assoc_type_binding",
            "trait Tr { type Out }\ntype A = Tr<Out = $LIT>",
        ),
        (
            "qualified_self_type",
            "trait Tr { type Out }\ntype A = <$LIT as Tr>::Out",
        ),
        (
            "qualified_trait_ref",
            "trait Tr { type Out }\ntype A = <u8 as $LIT>::Out",
        ),
        ("where_type_subject", "fn f<T>()\nwhere\n    $LIT: Copy\n{}"),
        // Pattern position that does not accept literals (`RecvArmPatScope`)
        (
            "recv_arm_pat",
            "msg M {\n    #[selector = 0x01]\n    Foo,\n}\ncontract C {\n    recv M {\n        $LIT {}\n    }\n}",
        ),
        // Attribute path positions
        ("outer_attr_path", "#[$LIT]\nfn f() {}"),
        ("inner_attr_path", "#![$LIT]"),
        ("unsafe_attr_path", "#[unsafe($LIT)]\nfn f() {}"),
        // Trait bounds / supertraits / where bounds
        ("generic_param_bound", "fn f<T: $LIT>() {}"),
        ("supertrait_bound", "trait Sub: $LIT {}"),
        ("where_trait_bound", "fn f<T>() where T: $LIT {}"),
        // `use` paths and aliases
        ("use_root", "use $LIT"),
        ("use_segment", "use a::$LIT"),
        ("use_tree_list", "use a::{$LIT}"),
        ("use_alias", "use a::foo as $LIT"),
        // Field / method access after `.`
        ("field_access", "fn f(x: u8) { let _ = x.$LIT }"),
        ("method_call", "fn f(x: u8) { let _ = x.$LIT() }"),
        // Path segments after `::`
        ("type_path_segment", "type A = foo::$LIT"),
        ("expr_path_segment", "fn f() { let _ = foo::$LIT }"),
        ("qualified_assoc_segment", "type A = <u8 as Tr>::$LIT"),
        // `recv` message path
        ("recv_msg_path", "contract C { recv $LIT {} }"),
        // Field, variant, parameter, closure, call label, record field, generic param, item names, top level
        ("struct_field_name", "struct S { $LIT: u8 }"),
        ("contract_field_name", "contract C { $LIT: u8 }"),
        ("msg_variant_name", "msg M { $LIT }"),
        ("fn_param_label", "fn f($LIT: u8) {}"),
        ("fn_param_name", "fn f(_ $LIT: u8) {}"),
        ("closure_param", "fn f() { let _ = |$LIT| 1 }"),
        ("call_arg_label", "fn f() { g($LIT: 1) }"),
        ("record_field_name", "fn f() { let _ = S { $LIT: 1 } }"),
        ("generic_param_name", "struct W<$LIT> {}"),
        ("item_fn_name", "fn $LIT() {}"),
        ("item_struct_name", "struct $LIT {}"),
        ("item_enum_name", "enum $LIT {}"),
        ("item_trait_name", "trait $LIT {}"),
        ("item_mod_name", "mod $LIT {}"),
        ("item_const_name", "const $LIT: u8 = 1"),
        ("item_type_name", "type $LIT = u8"),
        ("item_msg_name", "msg $LIT {}"),
        ("item_contract_name", "contract $LIT {}"),
        ("top_level", "$LIT"),
    ];

    for &(name, template) in parity_cases {
        let lit_start = template.find("$LIT").expect("placeholder");
        let str_src = template.replace("$LIT", "\"abc\"");
        let bstr_src = template.replace("$LIT", "b\"abc\"");
        for recovery in [RecoveryMode::Recover, RecoveryMode::NoRecover] {
            let (_, str_errors) = parse_source_file(&str_src, recovery);
            let (_, bstr_errors) = parse_source_file(&bstr_src, recovery);

            let str_summary: Vec<_> = str_errors
                .iter()
                .map(|e| (e.msg(), e.label(), e.range()))
                .collect();
            let bstr_summary: Vec<_> = bstr_errors
                .iter()
                .map(|e| {
                    (
                        e.msg(),
                        e.label(),
                        normalize_range_for_b_prefix(e.range(), lit_start),
                    )
                })
                .collect();
            assert_eq!(
                bstr_summary, str_summary,
                "position {name} ({recovery:?}) diverged from string literal:\nstr: {str_errors:#?}\nbstr: {bstr_errors:#?}"
            );
        }
    }
}

#[test]
fn mut_pattern_before_byte_string_does_not_embed_raw_token_text() {
    let multiline =
        "fn f(x: [u8; 3]) {\n    let mut b\"abc\n}\nfn second_fn() -> u8 {\n    42\n}\n";
    for recovery in [RecoveryMode::Recover, RecoveryMode::NoRecover] {
        let (_, errors) = parse_source_file(multiline, recovery);
        let unterminated: Vec<_> = errors
            .iter()
            .filter(|err| err.msg() == "unterminated byte string literal")
            .collect();
        assert_eq!(unterminated.len(), 1, "{recovery:?}: {errors:?}");
        for err in &errors {
            assert!(
                !err.msg().contains("second_fn") && !err.msg().contains("b\"abc"),
                "raw token text embedded in diagnostic ({recovery:?}): {err:?}"
            );
        }
    }

    for terminated in [
        "fn f(x: [u8; 3]) {\n    let mut b\"abc\" = x\n}\n",
        "fn f(x: [u8; 3]) {\n    match x { mut b\"abc\" => {}, _ => {} }\n}\n",
    ] {
        for recovery in [RecoveryMode::Recover, RecoveryMode::NoRecover] {
            let (_, errors) = parse_source_file(terminated, recovery);
            let disallowed: Vec<_> = errors
                .iter()
                .filter(|err| err.msg() == "byte string literals are not allowed in patterns")
                .collect();
            assert_eq!(
                disallowed.len(),
                1,
                "{terminated} ({recovery:?}): {errors:?}"
            );
            for err in &errors {
                assert!(
                    !err.msg().contains("b\"abc"),
                    "raw token text embedded in diagnostic ({recovery:?}): {err:?}"
                );
            }
        }
    }
}

#[test]
fn comparison_before_byte_string_is_not_misparsed_as_generic_args() {
    let source = "fn f(a: u8, b: u8, c: u8) -> (bool, bool) {\n    (a < b, c > b\"abc\")\n}\n";
    let (green, errors) = parse_source_file(source, RecoveryMode::Recover);
    assert!(errors.is_empty(), "{errors:?}");
    let root = SyntaxNode::new_root(green);
    assert_eq!(root.to_string(), source);
    assert_eq!(byte_string_values(&root), vec![Ok(b"abc".to_vec())]);
}

#[test]
fn b_prefix_does_not_capture_separate_ident_or_byte_char() {
    let source = "fn f(b: u8) {\n    let x = b\n    \"hello\"\n    let c = b'a'\n}\n";
    let (green, errors) = parse_source_file(source, RecoveryMode::Recover);
    assert!(errors.is_empty(), "{errors:?}");
    let root = SyntaxNode::new_root(green);
    assert!(
        root.descendants_with_tokens()
            .filter_map(NodeOrToken::into_token)
            .all(|tok| tok.kind() != SyntaxKind::ByteString)
    );
}
