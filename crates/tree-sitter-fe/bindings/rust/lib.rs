use tree_sitter_language::LanguageFn;

unsafe extern "C" {
    fn tree_sitter_fe() -> *const ();
}

pub const LANGUAGE: LanguageFn = unsafe { LanguageFn::from_raw(tree_sitter_fe) };

pub const HIGHLIGHTS_QUERY: &str = include_str!("../../queries/highlights.scm");

#[cfg(test)]
mod tests {
    #[test]
    fn manifest_constant_uses_clause() {
        let mut parser = tree_sitter::Parser::new();
        parser.set_language(&super::LANGUAGE.into()).unwrap();
        let tree = parser
            .parse(
                "pub const N: usize uses (Assets) = len(open(\"data.txt\"))\n",
                None,
            )
            .unwrap();
        let root = tree.root_node();
        let item = root.named_child(0).unwrap();
        assert!(!root.has_error(), "{}", root.to_sexp());
        assert_eq!(item.kind(), "const_definition");
        assert!(
            item.named_children(&mut item.walk())
                .any(|node| node.kind() == "uses_clause")
        );
    }

    #[test]
    fn comparisons_before_block_condition() {
        let mut parser = tree_sitter::Parser::new();
        parser.set_language(&super::LANGUAGE.into()).unwrap();
        let mut failures = Vec::new();
        for operand in [
            "!b",
            "(!b)",
            "! /* comment */ b",
            "~b",
            "b[0]",
            "b?",
            "b as u8",
            "(b as u8)",
            "b[0] as u8",
        ] {
            let source =
                format!("fn f() {{ (a < {operand}, if {{ true }} {{ 1 }} else {{ 2 }} > (z)) }}");
            let tree = parser.parse(&source, None).unwrap();
            let root = tree.root_node();
            let sexp = root.to_sexp();
            if root.has_error()
                || sexp.contains("generic_arg_list")
                || sexp.matches("binary_expression").count() != 2
            {
                failures.push((operand, sexp));
            }
        }
        assert!(failures.is_empty(), "{failures:#?}");
    }

    #[test]
    fn conditional_generic_headers() {
        let mut parser = tree_sitter::Parser::new();
        parser.set_language(&super::LANGUAGE.into()).unwrap();
        let mut failures = Vec::new();
        for source in [
            "fn f<T: Has<Item = if FLAG { A } else { B }>>() {}",
            "type T = Leaf<if { true } { u8 } else { u64 }>",
            "fn f() { quote { foo<${t}, if { true } { A } else { B }>(x) } }",
            "fn f() { quote { foo<(${t}, u8)>(x) } }",
            r#"fn f() { quote { foo<${pick("}", /* } */ t)}, u8>(x) } }"#,
            "fn f() { quote { foo<${pick(b'}', t)}, u8>(x) } }",
            "fn f() { quote { (a < b[0], if { true } { 1 } else { 2 } > (z)) } }",
            "type W = Leaf<if A { u8 } else if { true } { u8 } else { u64 }>",
            "fn f() { g(a < (b + 1), if { flag } { x } else { y } > (z)) }",
            "fn f() { foo<ctor(b + 1), if { true } { A } else { B }>(x) }",
            "fn f() { foo<(add(b + 1), u8)>(x) }",
            "fn f() { foo<(ctor<T,>(a+b), u8)>(x) }",
            "fn f() { foo<(ctor<ref>(a+b), u8)>(x) }",
            "fn f() { foo<(if A == { true } { B } else { C }, u8)>(x) }",
            "fn f() { foo<(if a < (b) { A } else { B }, u8)>(x) }",
            "fn f() { foo<(if a && match b { _ => true } { A } else { B }, u8)>(x) }",
            "fn f() { foo<(if a << 1 > { 1 } { A } else { B }, u8)>(x) }",
            "fn f() { foo<(if FLAG<<T as Trait>::Out> { A } else { B }, u8)>(x) }",
            "fn f() { foo<(if a < FLAG<<T as Trait>::Out> { A } else { B }, u8)>(x) }",
            "fn f() { foo<(if a < b && c > { 1 } { A } else { B }, u8)>(x) }",
            "fn f() { foo<(Wrap<<T as Trait>::Out>, u8)>(x) }",
            "fn f() { a < (b >> 1) }",
            "fn f() { foo<(if A { B } else { C }, u8)>(x) }",
            "fn f() { foo<(if let Foo { x } = value { A } else { B }, u8)>(x) }",
            "fn f() { g(a < (if flag { x } else { y } + 1), b > (z)) }",
            "type X = Leaf<if let Foo { x } = value { A } else { B }>",
            "fn f() { foo<(Leaf<{1}>, u8)>(x) }",
            "type U = Leaf<if (FLAG) { u8 } else { u64 }>",
            "type V = Leaf<if A <= { 1 } { u8 } else { u64 }>",
            "fn f() { g(a < b * 1, if { flag } { x } else { y } > (z)) }",
            "fn f() { g(a < b.field, if { flag } { x } else { y } > (z)) }",
            "fn f() { g(a < b & c, if { flag } { x } else { y } > (z)) }",
            "fn f() { g(a < b | c, if { flag } { x } else { y } > (z)) }",
            "fn f() { g(a < b != c, if { flag } { x } else { y } > (z)) }",
            r#"type T = Leaf<b'"'>"#,
            "fn f() { foo<b'+'>(x) }",
            "fn f() { foo<* -> *>(x) }",
            "fn f() { foo<ref *u8>(x) }",
            "fn f() { foo<!, (!, u8)>(x) }",
            "fn f() { foo<!\x0c, !\x0b>(x) }",
            "fn f() { foo<mut? [u8; 2], Alias, has>(x) }",
            "fn f() { foo<([u8; 2], <T as Tr>::Out)>(x) }",
            "fn f() { foo<ctor(~b, b[0], b?, b as u8)>(x) }",
            "fn f() { foo<*ref *u8>(x) }",
            "fn f() { foo<mut *u8>(x) }",
            "fn f() { foo<own *u8>(x) }",
            "fn f() { g(a < b + 1, if { flag } { x } else { y } > (z)) }",
            "fn f() { g(a < b - 1, if { flag } { x } else { y } > (z)) }",
            "fn f() { a < b == if flag { x } else { y } > (z) }",
            "fn f<T: Foo + Bar>(x: T) {}",
        ] {
            let tree = parser.parse(source, None).unwrap();
            let root = tree.root_node();
            let missing_args = source.find("foo<").is_some_and(|pos| {
                let start = pos + 3;
                let end = source.rfind(">(x)").unwrap() + 1;
                root.descendant_for_byte_range(start, end)
                    .is_none_or(|node| node.kind() != "generic_arg_list")
            });
            if root.has_error() || missing_args {
                failures.push((source, tree.root_node().to_sexp()));
            }
        }
        assert!(failures.is_empty(), "{failures:#?}");
    }

    #[test]
    fn const_uses_clause() {
        let mut parser = tree_sitter::Parser::new();
        parser.set_language(&super::LANGUAGE.into()).unwrap();
        let source = "const WORD: usize uses (Reflect) = size_of(u256)";
        let tree = parser.parse(source, None).unwrap();
        let root = tree.root_node();
        assert!(!root.has_error(), "{}", root.to_sexp());
        assert!(root.to_sexp().contains("(uses_clause "));
    }

    #[test]
    fn trait_qualified_call_types() {
        let mut parser = tree_sitter::Parser::new();
        parser.set_language(&super::LANGUAGE.into()).unwrap();
        for source in [
            "fn f(_ x: <S as Make>::choose(0)) {}",
            "fn g() { (<S as Make>::choose(0))::new() }",
        ] {
            let tree = parser.parse(source, None).unwrap();
            let root = tree.root_node();
            let parsed = root.to_sexp();
            assert!(!root.has_error(), "{source}: {parsed}");
            assert!(
                parsed.contains("(call_type (qualified_path_type "),
                "{source}: {parsed}"
            );
        }
    }

    #[test]
    fn callable_family_arguments_in_expression_paths() {
        let mut parser = tree_sitter::Parser::new();
        parser.set_language(&super::LANGUAGE.into()).unwrap();
        let mut failures = Vec::new();
        for (source, expected_node) in [
            (
                "fn f() { accept<trait Fn(u8) -> u16>() }",
                "trait_family_type",
            ),
            (
                "fn f() { accept<<T as Trait<trait FnMut(u8) -> u16>>::Out>() }",
                "trait_family_type",
            ),
            ("fn f(a: u8, b: u8) { let n = a < b }", "binary_expression"),
            ("fn f(a: u8, b: u8) { let n = a << b }", "binary_expression"),
        ] {
            let tree = parser.parse(source, None).unwrap();
            let root = tree.root_node();
            let parsed = root.to_sexp();
            if root.has_error() || !parsed.contains(expected_node) {
                failures.push((source, parsed));
            }
        }
        assert!(failures.is_empty(), "{failures:#?}");
    }

    #[test]
    fn family_keywords_are_ordinary_associated_binding_names() {
        let mut parser = tree_sitter::Parser::new();
        parser.set_language(&super::LANGUAGE.into()).unwrap();
        let source = "
trait Has { type Constraint
           type Fn
           type FnMut }
fn f<T: Has<Constraint = u8, Fn = u8, FnMut = u8>>() {}
";
        let tree = parser.parse(source, None).unwrap();
        let root = tree.root_node();
        let parsed = root.to_sexp();
        assert!(!root.has_error(), "{parsed}");
        assert_eq!(
            parsed.matches("(assoc_type_generic_arg ").count(),
            3,
            "{parsed}"
        );
    }

    #[test]
    fn family_keywords_are_ordinary_expression_and_pattern_names() {
        let mut parser = tree_sitter::Parser::new();
        parser.set_language(&super::LANGUAGE.into()).unwrap();
        let mut failures = Vec::new();
        for (source, expected_node) in [
            (
                "fn f(Constraint: u8) -> u8 { Constraint }",
                "(expression_statement (identifier))",
            ),
            ("fn f(Fn: u8) -> u8 { Fn }", "(parameter name: (identifier)"),
            (
                "fn f(_ x: u8) -> u8 {\n let FnMut = x\n FnMut\n}",
                "(let_statement name:",
            ),
            (
                "fn Fn(_ x: u8) -> u8 { x }\nfn f() -> u8 { Fn(7) }",
                "(call_expression function: (identifier)",
            ),
            (
                "struct Packet { Constraint: u8, Fn: u8, FnMut: u8 }\nfn f() -> u8 { Packet { Constraint: 1, Fn: 2, FnMut: 3 }.Constraint }",
                "(field_expression value: (record_expression",
            ),
            (
                "struct Packet { Constraint: u8 }\nfn f(_ x: Packet) -> u8 {\n let Packet { Constraint } = x\n Constraint\n}",
                "(record_pattern_field name: (identifier))",
            ),
            (
                "mod peer { pub const Fn: u8 = 7 }\nfn f() -> u8 { peer::Fn }",
                "(scoped_path path: (identifier) name: (identifier))",
            ),
        ] {
            let tree = parser.parse(source, None).unwrap();
            let root = tree.root_node();
            let parsed = root.to_sexp();
            if root.has_error() || !parsed.contains(expected_node) {
                failures.push((source, parsed));
            }
        }
        assert!(failures.is_empty(), "{failures:#?}");
    }

    #[test]
    fn computed_type_path_roots() {
        let mut parser = tree_sitter::Parser::new();
        parser
            .set_language(&super::LANGUAGE.into())
            .expect("Error loading Fe parser");
        for source in [
            "fn f() -> u32 { rpow(Pair, 3)::fft(5) }",
            "fn g() -> Pair<u256> { rpow(Pair, 1)<u256>::make(1, 2) }",
            "fn h() -> u32 { (if cond { A } else { B })::new() }",
            "fn item() -> Choice { pick(1)::Item { value: 1 } }",
            "fn check() { if pick(1)::FLAG { run() } }",
        ] {
            let tree = parser.parse(source, None).unwrap();
            let root = tree.root_node();
            assert!(
                !root.has_error(),
                "tree-sitter-fe failed to parse `{source}`:\n{}",
                root.to_sexp()
            );
        }
    }

    #[test]
    fn mod_expr_generate_definitions() {
        let language = super::LANGUAGE.into();
        let mut parser = tree_sitter::Parser::new();
        parser
            .set_language(&language)
            .expect("Error loading Fe parser");
        for (source, expect_with_expr) in [
            ("pub mod api = make_api()", false),
            (
                "mod block = {\n    let v = 2\n    quote { pub const Y: u256 = ${v} }\n}",
                false,
            ),
            (
                "#[cfg(target = \"wasm\")]\npub mod gated = make_items()",
                false,
            ),
            (
                "fn host() -> u256 {\n    mod m = quote { pub const X: u256 = 1 }\n    with (u256 = 1) { m::X }\n}",
                true,
            ),
        ] {
            let tree = parser.parse(source, None).unwrap();
            let root = tree.root_node();
            let sexp = root.to_sexp();
            assert!(
                !root.has_error(),
                "tree-sitter-fe failed to parse `{source}`:\n{sexp}"
            );
            assert!(
                sexp.contains("(mod_definition"),
                "expected mod_definition for `{source}`:\n{sexp}"
            );
            assert!(
                sexp.contains("generate_expr:"),
                "expected generate_expr field for `{source}`:\n{sexp}"
            );
            if expect_with_expr {
                assert!(
                    sexp.contains("(with_expression"),
                    "expected with_expression for `{source}`:\n{sexp}"
                );
            }
        }

        let outline_query =
            tree_sitter::Query::new(&language, include_str!("../../queries/outline.scm"))
                .expect("the outline query must match the grammar");
        let name_index = outline_query
            .capture_index_for_name("name")
            .expect("outline query should define @name");
        let source = "pub mod api = make_api()";
        let tree = parser.parse(source, None).unwrap();
        let mut cursor = tree_sitter::QueryCursor::new();
        use streaming_iterator::StreamingIterator as _;
        let mut matches = cursor.matches(&outline_query, tree.root_node(), source.as_bytes());
        let mut names = Vec::new();
        while let Some(m) = matches.next() {
            for capture in m.captures {
                if capture.index == name_index {
                    names.push(capture.node.utf8_text(source.as_bytes()).unwrap());
                }
            }
        }
        assert_eq!(names, vec!["api"]);

        let textobjects_query =
            tree_sitter::Query::new(&language, include_str!("../../queries/textobjects.scm"))
                .expect("the textobjects query must match the grammar");
        let around_index = textobjects_query
            .capture_index_for_name("class.around")
            .expect("textobjects query should define @class.around");
        let inside_index = textobjects_query
            .capture_index_for_name("class.inside")
            .expect("textobjects query should define @class.inside");
        for (source, expected_inside) in [
            ("pub mod api = make_api()", "make_api()"),
            (
                "pub mod block = {\n    quote { pub const X: u256 = 1 }\n}",
                "{\n    quote { pub const X: u256 = 1 }\n}",
            ),
            ("pub mod prov with (Gen)", "with (Gen)"),
        ] {
            let tree = parser.parse(source, None).unwrap();
            let root = tree.root_node();
            assert!(!root.has_error(), "{}", root.to_sexp());
            let mut cursor = tree_sitter::QueryCursor::new();
            let mut matches = cursor.matches(&textobjects_query, root, source.as_bytes());
            let mut around_count = 0;
            let mut inside_texts = Vec::new();
            while let Some(m) = matches.next() {
                for capture in m.captures {
                    if capture.index == around_index {
                        around_count += 1;
                    } else if capture.index == inside_index {
                        inside_texts.push(capture.node.utf8_text(source.as_bytes()).unwrap());
                    }
                }
            }
            assert_eq!(around_count, 1, "source: {source}");
            assert_eq!(inside_texts, vec![expected_inside], "source: {source}");
        }
    }

    #[test]
    fn import_attributes_on_extern_blocks_and_functions() {
        let mut parser = tree_sitter::Parser::new();
        parser.set_language(&super::LANGUAGE.into()).unwrap();
        for source in [
            "#[import(module = \"Canvas2D\")]\nextern {\n    #[import(name = \"fillRect\")]\n    pub fn fill_rect(_ ctx: u32, _ x: u32)\n}\n",
            "fn make() {\n    quote {\n        #[import(module = ${mod_name})]\n        extern {\n            #[import(name = ${fn_name})]\n            pub fn f(_ x: u32)\n        }\n    }\n}\n",
            "fn make() {\n    quote {\n        #[cfg(target = ${target})]\n        pub fn f() -> u32 { 1 }\n    }\n}\n",
        ] {
            let tree = parser.parse(source, None).unwrap();
            let root = tree.root_node();
            assert!(!root.has_error(), "{source}: {}", root.to_sexp());
        }
    }

    #[test]
    fn test_can_load_grammar() {
        let language = super::LANGUAGE.into();
        let mut parser = tree_sitter::Parser::new();
        parser
            .set_language(&language)
            .expect("Error loading Fe parser");
        tree_sitter::Query::new(&language, super::HIGHLIGHTS_QUERY)
            .expect("the highlight query must match the grammar");
    }
}
