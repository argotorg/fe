// Formatting tests are in tests/fixtures/*.fe with snapshot tests.
// See tests/format_snapshots.rs for the test harness.

#[test]
fn test_pretty_group_behavior() {
    use pretty::RcDoc;

    // Simulate: struct Point { x: i32, y: i32 }
    let sep: RcDoc<()> = RcDoc::text(",").append(RcDoc::line());
    let inner: RcDoc<()> = RcDoc::text("x: i32")
        .append(sep)
        .append(RcDoc::text("y: i32"));

    let fields: RcDoc<()> = RcDoc::text("{")
        .append(RcDoc::line().append(inner).nest(4))
        .append(RcDoc::line())
        .append(RcDoc::text("}"))
        .group();

    let doc: RcDoc<()> = RcDoc::text("struct Point ").append(fields);

    let mut output = Vec::new();
    doc.render(100, &mut output).unwrap();
    let result = String::from_utf8(output).unwrap();
    assert_eq!(result, "struct Point { x: i32, y: i32 }");
}

#[test]
fn test_struct_one_line() {
    let source = "struct Point{x:i32,y:i32}";
    let config = crate::Config::default();
    let result = crate::format_str(source, &config).unwrap();
    assert_eq!(result, "struct Point { x: i32, y: i32 }");
}

#[test]
fn ownership_syntax_formatting_round_trips() {
    let config = crate::Config::default();
    for args in [
        "",
        "core::marker::Droppable",
        "ingot::marker::Droppable",
        "core::marker::Droppable, core::marker::Clearable",
    ] {
        let header = format!("#![default_bounds({args})]");
        let source = format!(
            "{header}

pub   carry struct carry {{ carry:u256 }}
carry enum Choice{{First,Second}}
carry struct Tuple(u256,bool)
fn carry<T:?Droppable + Copy>(_ carry:own T)->T {{ carry }}
trait Container where Self:?Droppable {{
    type Out:?core::marker::Droppable
}}
fn generate() {{
    let _ = quote {{ carry enum Generated{{Only}} }}
}}
"
        );
        let formatted = crate::format_str(&source, &config).unwrap();
        assert!(formatted.starts_with(&header), "{formatted}");
        for expected in [
            "pub carry struct carry {",
            "carry: u256",
            "carry enum Choice",
            "carry struct Tuple(u256, bool)",
            "fn carry<T: ?Droppable + Copy>(_ carry: own T) -> T",
            "Self: ?Droppable",
            "type Out: ?core::marker::Droppable",
            "carry enum Generated",
        ] {
            assert!(formatted.contains(expected), "{expected}\n{formatted}");
        }
        assert_eq!(crate::format_str(&formatted, &config).unwrap(), formatted);
    }
}

#[test]
fn test_struct_with_comments_and_blank_lines() {
    let source = "// before

struct Point{x:i32,y:i32}

// after
";
    let config = crate::Config::default();
    let result = crate::format_str(source, &config).unwrap();
    assert!(result.contains("struct Point { x: i32, y: i32 }"));
    // Should preserve blank lines
    assert!(result.contains("\n\nstruct Point"));
    assert!(result.contains("}\n\n// after"));
}

#[test]
fn test_takes_array_single_param() {
    let source = "fn takes_array(arr:Array<i32,10>) {}";
    let config = crate::Config::default();
    let result = crate::format_str(source, &config).unwrap();
    assert_eq!(result, "fn takes_array(arr: Array<i32, 10>) {}");
}

#[test]
fn test_with_shorthand_preserves_content() {
    // Regression: `with (expr)` shorthand (no `Key = value`) was silently
    // deleted because WithParam::to_doc only looked for a Path child.
    let source = "fn test() {\n    with (counter) {\n        bump_twice()\n    }\n}\n";
    let config = crate::Config::default();
    let result = crate::format_str(source, &config).unwrap();
    assert!(
        result.contains("counter"),
        "formatter deleted with-param content! got:\n{result}"
    );
}

#[test]
fn test_computed_type_path_roots_idempotent() {
    let config = crate::Config::default();
    let cases = [
        "fn f() -> u32 {\n    rpow(Pair, 3)::fft(5)\n}\n",
        "fn g() -> Pair<u256> {\n    rpow(Pair, 1)<u256>::make(1, 2)\n}\n",
        "fn h() -> u32 {\n    (if true { A } else { B })::new()\n}\n",
        "fn with_comments() -> u32 {\n    (\n        // c\n        if true { A } else { B }\n    )::new()\n}\n",
    ];
    for source in cases {
        let first = crate::format_str(source, &config).unwrap();
        assert!(
            !first.contains("\n    ::"),
            "formatter dropped computed path root! got:\n{first}"
        );
        let second = crate::format_str(&first, &config).unwrap();
        assert_eq!(first, second, "formatter not idempotent on:\n{source}");
    }
}

#[test]
fn test_quote_and_spread_formatting_idempotent() {
    let source = r#"fn build() {
    let _ = quote {
        pub struct ${name} {
            pub x: u256,
            ${..fields},
        }
    }
    let _ = quote params { _ a: u8, ${..rest} }
    let _ = quote stmts {
        let a = 1
        ${..more}
    }
}
"#;
    let config = crate::Config::default();
    let once = crate::format_str(source, &config).unwrap();
    let twice = crate::format_str(&once, &config).unwrap();
    assert_eq!(once, twice, "quote formatting should be idempotent");
    assert!(once.contains("${..fields}"));
    assert!(once.contains("quote params"));
}

#[test]
fn test_impl_with_provider_formatting_idempotent() {
    let source = "impl<T> Weigh for Wrap<T> where T: Copy with (WeighDerive)\n";
    let config = crate::Config::default();
    let once = crate::format_str(source, &config).unwrap();
    let twice = crate::format_str(&once, &config).unwrap();
    assert_eq!(
        once, twice,
        "impl with provider formatting should be idempotent"
    );
    assert!(once.contains("with (WeighDerive)"));
}

#[test]
fn test_mod_with_provider_formatting_idempotent() {
    let source = "pub mod generated with (dep::MyGen<u256>)\nmod with {\n    pub fn keep() {}\n}\n";
    let config = crate::Config::default();
    let once = crate::format_str(source, &config).unwrap();
    let twice = crate::format_str(&once, &config).unwrap();
    assert_eq!(
        once, twice,
        "mod with provider formatting should be idempotent"
    );
    assert!(once.contains("pub mod generated with (dep::MyGen<u256>)"));
    assert!(once.contains("mod with {"));
}

#[test]
fn commented_generation_requests_keep_providers() {
    for source in [
        "pub mod // header\n generated with (// provider\n G)\n",
        "impl // header\n A for B with (// provider\n G)\n",
    ] {
        let config = crate::Config::default();
        let once = crate::format_str(source, &config).unwrap();
        assert!(
            once.contains("with") && once.contains("provider") && once.contains('G'),
            "{once}"
        );
        assert_eq!(once, crate::format_str(&once, &config).unwrap());
    }
}
