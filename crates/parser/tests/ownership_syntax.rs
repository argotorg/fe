use fe_parser::{
    RecoveryMode, SyntaxKind, SyntaxNode, TextRange, TextSize,
    ast::{self, prelude::AstNode},
    parse_source_file,
};

fn parse_ok(source: &str) -> SyntaxNode {
    let (green, errors) = parse_source_file(source, RecoveryMode::Recover);
    assert!(errors.is_empty(), "{source}\n{errors:?}");
    SyntaxNode::new_root(green)
}

fn span(source: &str, text: &str) -> TextRange {
    let start = source.find(text).unwrap();
    TextRange::at(TextSize::try_from(start).unwrap(), TextSize::of(text))
}

#[test]
fn ownership_syntax_preserves_default_bound_paths_and_spans() {
    for args in [
        "",
        "core::marker::Droppable",
        "ingot::marker::Droppable",
        "core::marker::Droppable, core::marker::Clearable",
    ] {
        let header = format!("#![default_bounds({args})]");
        let source = format!("// policy\n{header}\n\nfn relay<T>(_ value: own T) -> T {{ value }}");
        let root = ast::Root::cast(parse_ok(&source)).unwrap();
        let attrs = root.items().unwrap().inner_attr_list().unwrap();
        let header_attr = attrs.normal_attrs_named("default_bounds").next().unwrap();
        assert_eq!(header_attr.syntax().text_range(), span(&source, &header));

        let list = header_attr.args().unwrap();
        assert_eq!(
            list.syntax().text_range(),
            span(&source, &format!("({args})"))
        );
        let paths: Vec<_> = list.iter().map(|arg| arg.key().unwrap()).collect();
        let expected: Vec<_> = args.split(", ").filter(|p| !p.is_empty()).collect();
        assert_eq!(paths.len(), expected.len());
        for (path, name) in paths.iter().zip(expected) {
            assert_eq!(path.text(), name);
            assert_eq!(path.syntax().text_range(), span(&source, name));
            assert_eq!(path.segments().count(), 3);
        }
    }

    let source = "#![default_bounds(\n    core :: marker :: Droppable,\n)]";
    let root = ast::Root::cast(parse_ok(source)).unwrap();
    let attrs = root.items().unwrap().inner_attr_list().unwrap();
    let attr = attrs.normal_attrs_named("default_bounds").next().unwrap();
    let arg = attr.args().unwrap().iter().next().unwrap();
    let path = arg.key().unwrap();
    let segments: Vec<_> = path
        .segments()
        .map(|segment| segment.ident().unwrap().text().to_owned())
        .collect();
    assert_eq!(segments, ["core", "marker", "Droppable"]);
    assert_eq!(
        path.syntax().text_range(),
        span(source, "core :: marker :: Droppable")
    );
}

#[test]
fn ownership_syntax_reports_malformed_header_at_the_offending_token() {
    for (header, offending) in [
        ("#![default_bounds]", "]"),
        ("#![default_bounds(core::marker::Droppable<T>)]", "<"),
        ("#![default_bounds(core::marker::*)]", "*"),
        ("#![default_bounds(core::marker::Droppable = true)]", "="),
        ("#![default_bounds(make_marker()::Droppable)]", "("),
        ("#![default_bounds(42)]", "42"),
    ] {
        let (_, errors) = parse_source_file(header, RecoveryMode::Recover);
        assert!(
            errors.iter().any(|error| {
                let range = error.range();
                !range.is_empty()
                    && &header[usize::from(range.start())..usize::from(range.end())] == offending
                    && error.msg().contains("default bound")
            }),
            "{header}\n{errors:?}",
        );
    }
}

#[test]
fn ownership_syntax_distinguishes_nominal_modifiers_and_identifiers() {
    let source = "pub carry struct carry { carry: u256 }
carry enum Choice { Carry }
struct Plain {}
fn carry(carry: u256) -> u256 {
    let _ = quote {
        carry struct ${name} {}
        carry enum Generated { Empty }
    }
    let _ = quote { carry }
    let _ = carry(0)
    carry
}";
    let root = parse_ok(source);
    let structs: Vec<_> = root.descendants().filter_map(ast::Struct::cast).collect();
    assert_eq!(structs.len(), 3);
    assert_eq!(structs[0].name().unwrap().text(), "carry");
    assert_eq!(
        structs[0].carry_token().unwrap().text_range(),
        span(source, "carry")
    );
    assert!(structs[1].carry_token().is_none());
    assert!(structs[2].name_hole().is_some());
    assert!(structs[2].carry_token().is_some());

    let enums: Vec<_> = root.descendants().filter_map(ast::Enum::cast).collect();
    assert_eq!(enums.len(), 2);
    assert_eq!(enums[0].name().unwrap().text(), "Choice");
    assert_eq!(enums[1].name().unwrap().text(), "Generated");
    assert!(enums.iter().all(|item| item.carry_token().is_some()));
    assert_eq!(
        root.descendants()
            .filter(|node| node.kind() == SyntaxKind::QuoteItemList)
            .count(),
        1
    );

    let invalid = "carry fn invalid() {}";
    let (_, errors) = parse_source_file(invalid, RecoveryMode::Recover);
    assert!(
        errors
            .iter()
            .any(|error| error.range() == span(invalid, "carry"))
    );
}

#[test]
fn ownership_syntax_keeps_carry_in_quoted_modules() {
    let source = "fn provider() {
    let _ = quote {
        mod ${module_name} {
            carry struct Ticket {}
            pub carry enum Choice { Empty }
            fn read() -> u256 {
                let carry = 0
                carry
            }
        }
    }
}";
    let template = parse_ok(source);
    let quoted_module = template.descendants().find_map(ast::Mod::cast).unwrap();
    assert!(quoted_module.name_hole().is_some());

    let rendered = quoted_module
        .syntax()
        .text()
        .to_string()
        .replace("${module_name}", "generated");
    let parsed = parse_ok(&rendered);
    let generated_module = parsed.descendants().find_map(ast::Mod::cast).unwrap();
    assert_eq!(generated_module.name().unwrap().text(), "generated");

    for module in [quoted_module, generated_module] {
        let mut items = module.items().unwrap().into_iter();
        let Some(ast::ItemKind::Struct(ticket)) = items.next().unwrap().kind() else {
            panic!("expected a struct");
        };
        let Some(ast::ItemKind::Enum(choice)) = items.next().unwrap().kind() else {
            panic!("expected an enum");
        };
        assert_eq!(ticket.name().unwrap().text(), "Ticket");
        assert_eq!(choice.name().unwrap().text(), "Choice");
        assert!(ticket.carry_token().is_some());
        assert!(choice.carry_token().is_some());

        let binding = module
            .syntax()
            .descendants()
            .find_map(ast::LetStmt::cast)
            .unwrap();
        let ast::PatKind::Path(pattern) = binding.pat().unwrap().kind() else {
            panic!("expected an identifier pattern");
        };
        let name = pattern
            .path()
            .unwrap()
            .segments()
            .next()
            .unwrap()
            .ident()
            .unwrap();
        assert_eq!(name.text(), "carry");
        assert_eq!(name.kind(), SyntaxKind::Ident);
    }
}

#[test]
fn ownership_syntax_keeps_relaxations_on_each_bound() {
    let source = "trait Container where Self: ?Droppable {
    type Out: ?core::marker::Droppable
}
fn relay<T: ?Droppable + Copy, U>(_ value: own T) -> T
    where U: ?Droppable
{
    value
}";
    let root = parse_ok(source);
    let bounds: Vec<_> = root
        .descendants()
        .filter_map(ast::TypeBound::cast)
        .collect();
    assert_eq!(bounds.len(), 5);
    assert_eq!(
        bounds
            .iter()
            .map(|bound| bound.question_token().is_some())
            .collect::<Vec<_>>(),
        [true, true, true, false, true]
    );
    assert_eq!(
        bounds[1].trait_bound().unwrap().syntax().text().to_string(),
        "core::marker::Droppable"
    );
    let positions = bounds
        .iter()
        .filter_map(|bound| bound.question_token())
        .map(|token| token.text_range())
        .collect::<Vec<_>>();
    let expected = source
        .match_indices('?')
        .map(|(offset, _)| TextRange::at(TextSize::from(offset as u32), TextSize::from(1)))
        .collect::<Vec<_>>();
    assert_eq!(positions, expected);

    for source in ["fn bad<T: ?>() {}", "fn bad<T: ?mut Droppable>() {}"] {
        let (_, errors) = parse_source_file(source, RecoveryMode::Recover);
        assert!(!errors.is_empty(), "{source}");
    }
}

#[test]
fn ownership_syntax_recovers_at_the_end_of_a_spliced_argument() {
    for arg in [
        "${marker}",
        "core::marker::${marker}",
        "core::marker::Droppable = ${marker}",
    ] {
        let source = format!(
            "pub mod generated = quote {{ pub mod nested {{ #![default_bounds({arg})]\npub const VALUE: u256 = 1\n}} }}"
        );
        let (green, errors) = parse_source_file(&source, RecoveryMode::Recover);
        assert!(
            matches!(errors.as_slice(), [error] if error.msg().contains("default bound")),
            "{source}\n{errors:?}"
        );
        assert!(
            SyntaxNode::new_root(green)
                .descendants()
                .any(|node| node.kind() == SyntaxKind::Const)
        );
    }
}
