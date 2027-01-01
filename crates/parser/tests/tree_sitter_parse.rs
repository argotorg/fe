#![allow(clippy::print_stdout, clippy::print_stderr)]

use std::path::{Path, PathBuf};

use fe_parser::{RecoveryMode, parse_source_file};
use tree_sitter::Parser;

const MAX_ERRORS_PER_FILE: usize = 5;

// Files that are intentionally broken or contain fragments (not valid top-level Fe).
const EXCLUDED_FILES: &[&str] = &[
    "parse_error.fe", // cli_output: intentional parse error
];

fn new_parser() -> Parser {
    let mut parser = Parser::new();
    parser
        .set_language(&tree_sitter_fe::LANGUAGE.into())
        .expect("failed to load Fe grammar");
    parser
}

fn collect_fe_files(dir: &Path) -> Vec<PathBuf> {
    let mut files = Vec::new();
    collect_fe_files_recursive(dir, &mut files);
    files.sort();
    files
}

fn collect_fe_files_recursive(dir: &Path, files: &mut Vec<PathBuf>) {
    for entry in std::fs::read_dir(dir).unwrap_or_else(|e| panic!("{}: {e}", dir.display())) {
        let path = entry.unwrap().path();
        if path.is_dir() {
            collect_fe_files_recursive(&path, files);
        } else if path.extension().is_some_and(|ext| ext == "fe") {
            if let Some(name) = path.file_name().and_then(|n| n.to_str())
                && EXCLUDED_FILES.contains(&name)
            {
                continue;
            }
            files.push(path);
        }
    }
}

fn collect_errors(node: tree_sitter::Node, source: &str, errors: &mut Vec<String>) {
    if errors.len() >= MAX_ERRORS_PER_FILE {
        return;
    }
    if node.is_error() {
        let start = node.start_position();
        let snippet: String = source[node.byte_range()].chars().take(40).collect();
        errors.push(format!(
            "    ERROR at {}:{}: {:?}",
            start.row + 1,
            start.column + 1,
            snippet,
        ));
    } else if node.is_missing() {
        let start = node.start_position();
        errors.push(format!(
            "    MISSING {} at {}:{}",
            node.kind(),
            start.row + 1,
            start.column + 1,
        ));
    }
    let mut cursor = node.walk();
    for child in node.children(&mut cursor) {
        collect_errors(child, source, errors);
    }
}

fn parse_errors(parser: &mut Parser, source: &str) -> Vec<String> {
    let tree = parser.parse(source, None).expect("parser returned None");
    let mut errors = Vec::new();
    collect_errors(tree.root_node(), source, &mut errors);
    errors
}

fn body_expression_kinds(parser: &mut Parser, source: &str) -> Vec<String> {
    let tree = parser.parse(source, None).expect("parser returned None");
    let mut errors = Vec::new();
    collect_errors(tree.root_node(), source, &mut errors);
    assert!(
        errors.is_empty(),
        "unexpected parse errors:\n{}",
        errors.join("\n"),
    );

    let function = tree
        .root_node()
        .named_child(0)
        .expect("source should contain a function");
    let body = function
        .child_by_field_name("body")
        .expect("function should contain a body");
    (0..body.named_child_count())
        .filter_map(|index| body.named_child(index))
        .filter(|statement| statement.kind() == "expression_statement")
        .map(|statement| {
            statement
                .named_child(0)
                .expect("expression statement should contain an expression")
                .kind()
                .to_string()
        })
        .collect()
}

struct SuiteResult {
    label: String,
    total: usize,
    failures: Vec<String>,
}

fn run_suite(label: &str, dir: &Path, parser: &mut Parser) -> SuiteResult {
    let files = collect_fe_files(dir);
    assert!(!files.is_empty(), "no .fe files found in {}", dir.display());

    let mut failures = Vec::new();

    for (i, path) in files.iter().enumerate() {
        let relative = path.strip_prefix(dir).unwrap_or(path);
        eprintln!("    [{}/{}] {}", i + 1, files.len(), relative.display());
        let source = std::fs::read_to_string(path)
            .unwrap_or_else(|e| panic!("cannot read {}: {e}", path.display()));
        let tree = parser.parse(&source, None).expect("parser returned None");

        let mut errors = Vec::new();
        collect_errors(tree.root_node(), &source, &mut errors);

        if !errors.is_empty() {
            let truncated = if errors.len() >= MAX_ERRORS_PER_FILE {
                " ..."
            } else {
                ""
            };
            failures.push(format!(
                "  {}:\n{}{}",
                relative.display(),
                errors.join("\n"),
                truncated,
            ));
        }
    }

    SuiteResult {
        label: label.to_string(),
        total: files.len(),
        failures,
    }
}

fn format_report(results: &[SuiteResult]) -> String {
    let total_files: usize = results.iter().map(|r| r.total).sum();
    let total_failures: usize = results.iter().map(|r| r.failures.len()).sum();
    let total_passed = total_files - total_failures;

    let mut report = format!(
        "\ntree-sitter: {total_passed}/{total_files} passed ({:.1}%)\n",
        100.0 * total_passed as f64 / total_files as f64,
    );
    for result in results {
        if !result.failures.is_empty() {
            report.push_str(&format!(
                "\n[{}] ({}/{} failed):\n{}\n",
                result.label,
                result.failures.len(),
                result.total,
                result.failures.join("\n"),
            ));
        }
    }
    report
}

#[test]
fn tree_sitter_parse_newline_lt_continuations() {
    let mut parser = new_parser();
    let cases = [
        (
            "bare_newline_lt",
            "fn f(x: i32, y: i32) {\n    let a = x\n        < y\n}\n",
            true,
        ),
        (
            "bare_newline_lshift",
            "fn f(x: i32, y: i32) {\n    let a = x\n        << y\n}\n",
            true,
        ),
        (
            "delimited_newline_lt",
            "fn f(x: i32, y: i32) {\n    let a = (\n        x\n        < y\n    )\n}\n",
            false,
        ),
        (
            "delimited_newline_lshift",
            "fn f(x: i32, y: i32) {\n    let a = (\n        x\n        << y\n    )\n}\n",
            false,
        ),
        (
            "newline_lte",
            "fn f(x: i32, y: i32) {\n    let a = x\n        <= y\n}\n",
            false,
        ),
        (
            "newline_lshift_assign",
            "fn f(x: i32, y: i32) {\n    var a = x\n    a\n        <<= y\n}\n",
            false,
        ),
        (
            "newline_nested_qualified_path",
            "trait Foo { fn assoc() {} }\ntrait Bar { fn baz() {} }\nstruct T {}\n\nfn f(x: i32) {\n    x\n    <<T as Foo>::Assoc as Bar>::baz()\n}\n",
            false,
        ),
    ];

    for (name, source, should_error) in cases {
        let errors = parse_errors(&mut parser, source);
        if should_error {
            assert!(
                !errors.is_empty(),
                "expected parse error for {name}, but parse succeeded",
            );
        } else {
            assert!(
                errors.is_empty(),
                "unexpected parse errors for {name}:\n{}",
                errors.join("\n"),
            );
        }
    }
}

/// The compiler reads a `<<` as generic arguments when a qualified path follows,
/// in expression position as well as in type position, so the grammar has to
/// agree or editors flag valid code. A `<<` with anything else after it is still
/// a shift.
#[test]
fn tree_sitter_parse_qualified_first_generic_arg_in_expressions() {
    let mut parser = new_parser();

    const PRELUDE: &str =
        "trait Model {\n    type Point\n}\nstruct Wrapped<T> {\n    value: T,\n}\nstruct M {}\n";

    let accepted = [
        (
            "associated_function_call",
            "fn f(p: u256) -> Wrapped<<M as Model>::Point> {\n    Wrapped<<M as Model>::Point>::new(p)\n}\n",
        ),
        (
            "record_literal",
            "fn f(p: u256) -> Wrapped<<M as Model>::Point> {\n    Wrapped<<M as Model>::Point> { value: p }\n}\n",
        ),
        (
            "method_call",
            "fn f(w: Wrapped<u256>, p: u256) -> u256 {\n    w.pick<<M as Model>::Point>(p)\n}\n",
        ),
    ];

    for (name, body) in accepted {
        let source = format!("{PRELUDE}{body}");
        let errors = parse_errors(&mut parser, &source);
        assert!(
            errors.is_empty(),
            "unexpected parse errors for {name}:\n{}",
            errors.join("\n"),
        );
    }

    // `<<` followed by an operand rather than a qualified path is a shift, and a
    // qualified operand whose `>` is a comparison rather than `>::` still is.
    assert_eq!(
        body_expression_kinds(
            &mut parser,
            "fn shift(value: u256, bits: u8) -> u256 {\n    value << bits as u256 >> 1\n}\n",
        ),
        ["binary_expression"],
    );
    assert_eq!(
        body_expression_kinds(
            &mut parser,
            "fn compare(value: u8, limit: u8) -> bool {\n    value << <M as Model>::BITS > limit\n}\n",
        ),
        ["binary_expression"],
    );

    // Deciding a `<<` means looking ahead for `>::`, and the lookahead runs on to
    // the end of the enclosing block before giving up. Text inside a string or a
    // comment is not code, so a `>::` there leaves an ordinary shift alone.
    let shift_then_text = [
        (
            "string_holding_gt_colon2",
            "fn f(x: u256, y: u256) -> u256 {\n    let a = x << y\n    let s = \"a>::b\"\n    a\n}\n",
        ),
        (
            "line_comment_holding_gt_colon2",
            "fn f(x: u256, y: u256) -> u256 {\n    let a = x << y\n    // note a>::b\n    a\n}\n",
        ),
        (
            "block_comment_holding_gt_colon2",
            "fn f(x: u256, y: u256) -> u256 {\n    let a = x << y\n    /* note a>::b */\n    a\n}\n",
        ),
        (
            "shift_assign_then_string",
            "fn f(x: u256, y: u256) -> u256 {\n    var a = x\n    a <<= y\n    let s = \"a>::b\"\n    a\n}\n",
        ),
    ];
    for (name, source) in shift_then_text {
        let errors = parse_errors(&mut parser, source);
        assert!(
            errors.is_empty(),
            "unexpected parse errors for {name}:\n{}",
            errors.join("\n"),
        );
    }
}

#[test]
fn tree_sitter_matches_line_start_star_policy() {
    let mut parser = new_parser();

    assert_eq!(
        body_expression_kinds(
            &mut parser,
            "fn choose(value: u256, pointer: *u256) -> u256 {\n    value\n    *pointer\n}\n",
        ),
        ["identifier", "unary_expression"],
    );
    assert_eq!(
        body_expression_kinds(
            &mut parser,
            "fn multiply(value: u256, rhs: u256) -> u256 {\n    value *\n        rhs\n}\n",
        ),
        ["binary_expression"],
    );
    assert_eq!(
        body_expression_kinds(
            &mut parser,
            "fn update(mut value: u256, rhs: u256) {\n    value\n        *= rhs\n}\n",
        ),
        ["augmented_assignment_expression"],
    );
    assert_eq!(
        body_expression_kinds(
            &mut parser,
            "fn power(value: u256, rhs: u256) -> u256 {\n    value\n        ** rhs\n}\n",
        ),
        ["binary_expression"],
    );
}

#[test]
fn tree_sitter_parse_condition_or_chains() {
    let mut parser = new_parser();
    let cases = [
        (
            "chained_or",
            "fn f(a: bool, b: bool, c: bool) {\n    if a || b || c {}\n}\n",
            false,
        ),
        (
            "let_then_or",
            "fn f(opt: Option<bool>, ready: bool) {\n    if let Some(value) = opt || ready {}\n}\n",
            true,
        ),
        (
            "or_then_let",
            "fn f(opt: Option<bool>, ready: bool) {\n    if ready || let Some(value) = opt {}\n}\n",
            true,
        ),
    ];

    for (name, source, should_error) in cases {
        let errors = parse_errors(&mut parser, source);
        assert_eq!(
            !errors.is_empty(),
            should_error,
            "unexpected parse result for {name}: {}",
            errors.join("\n"),
        );
    }
}

/// Strict test: these suites must parse with zero errors.
/// Covers syntax_node fixtures, formatter fixtures, and the core/std ingots.
#[test]
fn tree_sitter_parse_strict() {
    let mut parser = new_parser();
    let manifest = Path::new(env!("CARGO_MANIFEST_DIR"));

    let suites: &[(&str, PathBuf)] = &[
        ("items", manifest.join("test_files/syntax_node/items")),
        ("structs", manifest.join("test_files/syntax_node/structs")),
        ("stmts", manifest.join("test_files/syntax_node/stmts")),
        ("exprs", manifest.join("test_files/syntax_node/exprs")),
        // pats/ excluded: standalone patterns aren't valid top-level Fe.
        ("fmt", manifest.join("../fmt/tests/fixtures")),
        ("core", manifest.join("../../ingots/core/src")),
        ("std", manifest.join("../../ingots/std/src")),
    ];

    let mut results = Vec::new();
    for (label, dir) in suites {
        results.push(run_suite(label, dir, &mut parser));
    }

    let total_failures: usize = results.iter().map(|r| r.failures.len()).sum();
    if total_failures > 0 {
        panic!("{}", format_report(&results));
    }
}

/// Broader coverage test: parses all Fe fixtures across the repo.
/// Tracks progress and prevents regressions — the grammar must parse at
/// least MINIMUM_PASS_RATE percent of files. As the grammar improves,
/// ratchet this number up.
#[test]
fn tree_sitter_parse_coverage() {
    const MINIMUM_PASS_RATE: f64 = 83.0;

    let mut parser = new_parser();
    let manifest = Path::new(env!("CARGO_MANIFEST_DIR"));

    let suites: &[(&str, PathBuf)] = &[
        // fe crate integration tests
        ("fe_test", manifest.join("../fe/tests/fixtures/fe_test")),
        (
            "fe_test_runner",
            manifest.join("../fe/tests/fixtures/fe_test_runner"),
        ),
        (
            "cli_output",
            manifest.join("../fe/tests/fixtures/cli_output"),
        ),
        // uitest fixtures (excluding parser/ which has intentional errors)
        (
            "uitest_names",
            manifest.join("../uitest/fixtures/name_resolution"),
        ),
        ("uitest_ty", manifest.join("../uitest/fixtures/ty")),
        ("uitest_tyck", manifest.join("../uitest/fixtures/ty_check")),
    ];

    let mut results = Vec::new();
    for (label, dir) in suites {
        if dir.exists() {
            results.push(run_suite(label, dir, &mut parser));
        } else {
            eprintln!("  skipping {label}: {} not found", dir.display());
        }
    }

    let total_files: usize = results.iter().map(|r| r.total).sum();
    let total_failures: usize = results.iter().map(|r| r.failures.len()).sum();
    let total_passed = total_files - total_failures;
    let pass_rate = 100.0 * total_passed as f64 / total_files as f64;

    let report = format_report(&results);
    eprintln!("{report}");

    assert!(
        pass_rate >= MINIMUM_PASS_RATE,
        "tree-sitter coverage regressed: {pass_rate:.1}% < {MINIMUM_PASS_RATE}%\n{report}",
    );
}

#[test]
fn tree_sitter_matches_string_escape_policy() {
    let mut parser = new_parser();
    for (literal, valid) in [
        (r#""\"\\\n\r\t""#, true),
        (r#""\\n""#, true),
        (r#""tail\\""#, true),
        (r#""'é🦀""#, true),
        ("\"first\nsecond\"", true),
        (r#""""#, true),
        (r#""\'""#, false),
        (r#""\0""#, false),
        (r#""\x41""#, false),
        (r#""\u{41}""#, false),
        (r#""\q""#, false),
        (r#""\é""#, false),
    ] {
        let source = format!("fn literal() {{ let text = {literal} }}");
        let (_, errors) = parse_source_file(&source, RecoveryMode::Recover);
        assert_eq!(errors.is_empty(), valid, "{source}: {errors:?}");
        let errors = parse_errors(&mut parser, &source);
        assert_eq!(errors.is_empty(), valid, "{source}: {errors:?}");
    }
}

/// An item with a `where` clause as a parser reads it: its kind, whether a
/// function has a body, and the kind of each of its `where` predicates, in
/// order.
#[derive(Debug, PartialEq, Eq)]
struct ItemShape {
    kind: &'static str,
    /// Whether the item has a body, for functions only.
    body: Option<bool>,
    predicates: Vec<&'static str>,
}

fn parser_item_shapes(source: &str) -> Vec<ItemShape> {
    use fe_parser::{SyntaxKind, SyntaxNode};
    let (green, _) = parse_source_file(source, RecoveryMode::NoRecover);
    SyntaxNode::new_root(green)
        .descendants()
        .filter_map(|item| {
            let kind = match item.kind() {
                SyntaxKind::Func => "function",
                SyntaxKind::Struct => "struct",
                SyntaxKind::Enum => "enum",
                SyntaxKind::Impl => "impl",
                SyntaxKind::ImplTrait => "impl trait",
                SyntaxKind::Trait => "trait",
                _ => return None,
            };
            // A function's `where` clause is part of its signature.
            let clauses = item
                .children()
                .flat_map(|child| {
                    if child.kind() == SyntaxKind::FuncSignature {
                        child.children().collect()
                    } else {
                        vec![child]
                    }
                })
                .filter(|child| child.kind() == SyntaxKind::WhereClause);
            Some(ItemShape {
                kind,
                body: (kind == "function").then(|| {
                    item.children()
                        .any(|child| child.kind() == SyntaxKind::BlockExpr)
                }),
                predicates: clauses
                    .flat_map(|clause| clause.children())
                    .filter_map(|predicate| match predicate.kind() {
                        SyntaxKind::WherePredicate => Some("type bound"),
                        SyntaxKind::WhereConstPredicate => Some("condition"),
                        _ => None,
                    })
                    .collect(),
            })
        })
        .collect()
}

fn tree_sitter_item_shapes(parser: &mut Parser, source: &str) -> Vec<ItemShape> {
    fn walk(node: tree_sitter::Node, shapes: &mut Vec<ItemShape>) {
        let kind = match node.kind() {
            "function_definition" => Some("function"),
            "struct_definition" => Some("struct"),
            "enum_definition" => Some("enum"),
            "impl_block" => Some("impl"),
            "impl_trait" => Some("impl trait"),
            "trait_definition" => Some("trait"),
            _ => None,
        };
        if let Some(kind) = kind {
            let mut cursor = node.walk();
            let predicates = node
                .named_children(&mut cursor)
                .filter(|child| child.kind() == "where_clause")
                .flat_map(|clause| {
                    let mut cursor = clause.walk();
                    clause
                        .named_children(&mut cursor)
                        .filter_map(|predicate| match predicate.kind() {
                            "where_predicate" => Some("type bound"),
                            "where_const_predicate" => Some("condition"),
                            _ => None,
                        })
                        .collect::<Vec<_>>()
                })
                .collect();
            shapes.push(ItemShape {
                kind,
                body: (kind == "function").then(|| node.child_by_field_name("body").is_some()),
                predicates,
            });
        }
        let mut cursor = node.walk();
        for child in node.children(&mut cursor) {
            walk(child, shapes);
        }
    }
    let tree = parser.parse(source, None).expect("parser returned None");
    let mut shapes = Vec::new();
    walk(tree.root_node(), &mut shapes);
    shapes
}

/// Files in the agreement corpus that the tree-sitter grammar cannot read for
/// reasons unrelated to `where` clauses, as on master: a block in a generic
/// parameter's default, and generic arguments on a pattern or record path.
const TREE_SITTER_UNREADABLE: &[&str] = &[
    "anonymous_constants_report_requirements_once_at_their_position/positions.fe",
    "type_parameter_defaults_check_every_written_constant/dropped_by_an_alias.fe",
    "types_written_before_a_path_separator_are_checked/expression_paths.fe",
    "written_types_report_their_conditions_once/const_parameter_defaults.fe",
];

/// The tree-sitter grammar and the compiler's parser read the `where` clause
/// of each function, struct, enum, impl and trait the same way, and each
/// function's body: which block is the body and which is a braced
/// condition, and where one predicate ends and the next starts.
#[test]
fn tree_sitter_agrees_on_where_clauses_and_function_bodies() {
    let mut parser = new_parser();
    let manifest = Path::new(env!("CARGO_MANIFEST_DIR"));
    let const_where_fixtures = manifest.join("../uitest/fixtures/ty_check/const_where");
    let malformed_condition =
        const_where_fixtures.join("unparsable_condition_reports_only_the_parse_error.fe");
    let mut checked_malformed_condition = false;
    let dirs = [
        manifest.join("test_files/syntax_node/items"),
        manifest.join("../fmt/tests/fixtures"),
        const_where_fixtures,
        manifest.join("../../ingots/core/src"),
        manifest.join("../../ingots/std/src"),
    ];
    let mut disagreements = Vec::new();
    // The item kinds seen with at least one predicate, so that no kind
    // agrees only because neither parser found its `where` clause.
    let mut compared = std::collections::BTreeSet::new();
    for dir in &dirs {
        for path in collect_fe_files(dir) {
            if TREE_SITTER_UNREADABLE
                .iter()
                .any(|unreadable| path.ends_with(unreadable))
            {
                continue;
            }
            let source = std::fs::read_to_string(&path)
                .unwrap_or_else(|e| panic!("{}: {e}", path.display()))
                .replace("\r\n", "\n");
            if path == malformed_condition {
                let (_, native_errors) = parse_source_file(&source, RecoveryMode::NoRecover);
                let tree_sitter_errors = parse_errors(&mut parser, &source);
                assert!(!native_errors.is_empty(), "native parser accepted {source}");
                assert!(
                    !tree_sitter_errors.is_empty(),
                    "tree-sitter accepted {source}"
                );
                checked_malformed_condition = true;
                continue;
            }
            let expected = parser_item_shapes(&source);
            let found = tree_sitter_item_shapes(&mut parser, &source);
            compared.extend(
                expected
                    .iter()
                    .filter(|shape| !shape.predicates.is_empty())
                    .map(|shape| shape.kind),
            );
            if expected != found {
                disagreements.push(format!(
                    "{}:\n  parser:      {expected:?}\n  tree-sitter: {found:?}",
                    path.display()
                ));
            }
        }
    }
    assert!(
        checked_malformed_condition,
        "missing malformed condition fixture"
    );
    assert!(disagreements.is_empty(), "{}", disagreements.join("\n"));
    assert_eq!(
        compared.into_iter().collect::<Vec<_>>(),
        ["enum", "function", "impl", "impl trait", "struct", "trait"],
    );
}

/// A record initializer's `{` has to follow the path on the same line, in the
/// compiler's parser and in the grammar alike. On a later line the braces are
/// a block, with or without a comment in between.
#[test]
fn tree_sitter_agrees_on_record_initializer_brace_line() {
    fn parser_records(source: &str) -> usize {
        use fe_parser::{SyntaxKind, SyntaxNode};
        let (green, _) = parse_source_file(source, RecoveryMode::NoRecover);
        SyntaxNode::new_root(green)
            .descendants()
            .filter(|node| node.kind() == SyntaxKind::RecordInitExpr)
            .count()
    }

    fn tree_sitter_records(parser: &mut Parser, source: &str) -> usize {
        fn walk(node: tree_sitter::Node) -> usize {
            let mut cursor = node.walk();
            usize::from(node.kind() == "record_expression")
                + node.children(&mut cursor).map(walk).sum::<usize>()
        }
        let tree = parser.parse(source, None).expect("parser returned None");
        walk(tree.root_node())
    }

    let mut parser = new_parser();
    let cases = [
        (
            "brace_on_next_line",
            "fn f() {\n    let p = Point\n    { x: 1, y: 2 }\n}\n",
            0,
        ),
        (
            "comment_then_brace_on_next_line",
            "fn f() {\n    let p = Point // note\n    { x: 1 }\n}\n",
            0,
        ),
        (
            "block_statement_after_a_path",
            "fn f() {\n    var s = a\n    { s = s + 1 }\n}\n",
            0,
        ),
        (
            "brace_on_the_paths_line",
            "fn f() {\n    let p = Point {\n        x: 1,\n        y: 2,\n    }\n}\n",
            1,
        ),
    ];
    for (name, source, expected) in cases {
        assert_eq!(parser_records(source), expected, "parser: {name}");
        assert_eq!(
            tree_sitter_records(&mut parser, source),
            expected,
            "tree-sitter: {name}",
        );
    }
}

/// What a parser made of a source: a rejection, or the number of record
/// initializers in an accepted tree.
#[derive(Debug, PartialEq, Eq)]
enum Outcome {
    Rejected,
    Records(usize),
}

fn parser_outcome(source: &str) -> Outcome {
    use fe_parser::{SyntaxKind, SyntaxNode};
    let (green, errors) = parse_source_file(source, RecoveryMode::Recover);
    if !errors.is_empty() {
        return Outcome::Rejected;
    }
    Outcome::Records(
        SyntaxNode::new_root(green)
            .descendants()
            .filter(|node| node.kind() == SyntaxKind::RecordInitExpr)
            .count(),
    )
}

/// The number of record expressions in the tree, errors or not.
fn tree_sitter_record_nodes(parser: &mut Parser, source: &str) -> (usize, bool) {
    fn walk(node: tree_sitter::Node) -> usize {
        let mut cursor = node.walk();
        usize::from(node.kind() == "record_expression")
            + node.children(&mut cursor).map(walk).sum::<usize>()
    }
    let tree = parser.parse(source, None).expect("parser returned None");
    (walk(tree.root_node()), tree.root_node().has_error())
}

fn tree_sitter_outcome(parser: &mut Parser, source: &str) -> Outcome {
    match tree_sitter_record_nodes(parser, source) {
        (_, true) => Outcome::Rejected,
        (records, false) => Outcome::Records(records),
    }
}

/// The same-line rule for a record initializer's `{` holds inside delimiters
/// and operators as well, where the grammar's automatic semicolon cannot
/// separate the path from the braces. Each context is written with the brace
/// on the path's line, and with something between the path and the brace that
/// the compiler's parser does not read through: a line break, a line comment,
/// a block comment (which it does not have: `/` and `*` are operators there),
/// and combinations, including a line break hidden inside a block comment.
/// Both parsers reject all of those sources: none is read as a record
/// initializer in either of them.
#[test]
fn tree_sitter_agrees_on_record_initializer_brace_line_in_nested_contexts() {
    // `@` marks the spot between a path and its brace. The last column is
    // what both parsers make of the source when the brace is on the path's
    // line: `None` where a record initializer is not allowed (a condition or
    // a scrutinee).
    const CONTEXTS: &[(&str, &str, Option<usize>)] = &[
        ("argument", "consume(Point@{ x: 1 })", Some(1)),
        ("named_argument", "consume(p: Point@{ x: 1 })", Some(1)),
        ("parentheses", "let a = (Point@{ x: 1 })", Some(1)),
        ("array", "let a = [Point@{ x: 1 }]", Some(1)),
        ("tuple", "let a = (Point@{ x: 1 }, 2)", Some(1)),
        ("index", "let a = b[Point@{ x: 1 }]", Some(1)),
        ("match_scrutinee", "match Point@{ x: 1 } { _ => 0 }", None),
        ("if_condition", "if Point@{ x: 1 } { 0 }", None),
        ("return_operand", "return Point@{ x: 1 }", Some(1)),
        ("binary_right_side", "let a = b + Point@{ x: 1 }", Some(1)),
        (
            "field_value",
            "let a = Outer@{ inner: Point@{ x: 1 } }",
            Some(2),
        ),
        (
            "generic_path_argument",
            "consume(Point<u8>@{ x: 1 })",
            Some(1),
        ),
        (
            "generic_path_statement",
            "let a = Point<u8>@{ x: 1 }",
            Some(1),
        ),
    ];
    const NOT_ON_THE_PATHS_LINE: &[(&str, &str)] = &[
        ("next_line", "\n    "),
        ("comment_then_next_line", " // note\n    "),
        ("block_comment_on_next_line", "\n    /* note */ "),
        ("line_then_block_comment", " // note\n    /* note */ "),
        ("block_comment_with_a_line_break", " /* note\n    */ "),
        ("block_comment_then_next_line", " /* note */\n    "),
        ("block_comment_on_the_same_line", " /* note */ "),
    ];

    let mut parser = new_parser();
    let mut rows = Vec::new();
    let mut failures = Vec::new();
    for (context, template, same_line_records) in CONTEXTS {
        let mut layouts = vec![(
            "same_line",
            " ",
            same_line_records.map_or(Outcome::Rejected, Outcome::Records),
        )];
        layouts.extend(
            NOT_ON_THE_PATHS_LINE
                .iter()
                .map(|(layout, separator)| (*layout, *separator, Outcome::Rejected)),
        );
        for (layout, separator, expected) in layouts {
            // Not compared: the compiler's parser never reads a record
            // initializer as the right operand of a binary operator, whatever
            // the layout, while the grammar does. Unrelated to the brace line.
            if *context == "binary_right_side" && layout == "same_line" {
                continue;
            }
            let source = format!("fn f() {{\n    {}\n}}\n", template.replace('@', separator));
            let from_parser = parser_outcome(&source);
            let from_grammar = tree_sitter_outcome(&mut parser, &source);
            let ok = from_parser == expected && from_grammar == expected;
            rows.push(format!(
                "{} {context}/{layout}: parser {from_parser:?}, tree-sitter {from_grammar:?}, expected {expected:?}",
                if ok { "ok      " } else { "MISMATCH" },
            ));
            if !ok {
                failures.push(format!("{context}/{layout}"));
            }
        }
    }
    assert!(failures.is_empty(), "\n{}", rows.join("\n"));
}

/// A block after an operator is that operator's operand, never a record
/// body: the scanner that looks for a brace after a path may have consumed
/// the operator's first character when it decides. Every operator that can
/// stand between a path and a block on the same line, in a statement and
/// inside delimiters, is read the same way by both parsers, and in neither
/// is the block a record initializer.
#[test]
fn tree_sitter_agrees_that_a_block_after_an_operator_is_not_a_record_body() {
    const OPERATORS: &[&str] = &[
        "+", "-", "*", "/", "%", "&", "|", "^", "<<", ">>", "==", "!=", "<", ">", "<=", ">=", "&&",
        "||", "=", "+=", "-=", "*=", "/=", "%=", "&=", "|=", "^=", "<<=", ">>=", "**", "..", "..=",
        "as", ".",
    ];
    let mut parser = new_parser();
    let mut rows = Vec::new();
    let mut failures = Vec::new();
    for operator in OPERATORS {
        for template in [
            "let x = a @ { 2 }",
            "consume(a @ { 2 })",
            "let x = [a @ { 2 }]",
            "x = a @ { 2 }",
        ] {
            let source = format!("fn f() {{\n    {}\n}}\n", template.replace('@', operator));
            let from_parser = parser_outcome(&source);
            let from_grammar = tree_sitter_outcome(&mut parser, &source);
            let (records, _) = tree_sitter_record_nodes(&mut parser, &source);
            let ok = from_parser == from_grammar && records == 0;
            rows.push(format!(
                "{} `{}`: parser {from_parser:?}, tree-sitter {from_grammar:?}, {records} record expressions",
                if ok { "ok      " } else { "MISMATCH" },
                source.lines().nth(1).unwrap_or_default().trim(),
            ));
            if !ok {
                failures.push(source);
            }
        }
    }
    assert!(failures.is_empty(), "\n{}", rows.join("\n"));
}

/// Inside the head of an `if`, `while`, `match` or `for`, a `{` after a path
/// opens the body, not a record initializer, and the compiler's parser reads
/// no record initializer there. It does read one where an assignment's right
/// side starts, even in a condition or a scrutinee, because that operand is
/// parsed as a full expression. The grammar reads both the same way, and a
/// block after a condition on a later line stays a block.
#[test]
fn tree_sitter_agrees_on_record_initializers_in_conditions() {
    let cases: &[(&str, Outcome)] = &[
        // An assignment operand may be a record initializer.
        (
            "fn f() { match a = Point { x: 1 } { _ => 0 } }",
            Outcome::Records(1),
        ),
        ("fn f() { if a = Point { x: 1 } { } }", Outcome::Records(1)),
        (
            "fn f() { while a = Point { x: 1 } { } }",
            Outcome::Records(1),
        ),
        (
            "fn f() { if a = (Point { x: 1 }) { } }",
            Outcome::Records(1),
        ),
        // Elsewhere in a condition the braces are the body.
        // (Not compared: a record initializer after a unary operator or after a
        // compound assignment in a condition, which the compiler's parser refuses
        // and the grammar still reads, as it did before.)
        ("fn f() { if Point { x: 1 } { } }", Outcome::Rejected),
        ("fn f() { if a == Point { x: 1 } { } }", Outcome::Rejected),
        (
            "fn f() { if let p = Point { x: 1 } { } }",
            Outcome::Rejected,
        ),
        ("fn f() { for x in Point { x: 1 } { } }", Outcome::Rejected),
        (
            "fn f() { match Point { x: 1 } { _ => 0 } }",
            Outcome::Rejected,
        ),
        // Plain conditions keep their blocks, also on the next line.
        ("fn f() { if a || b || c { } }", Outcome::Records(0)),
        ("fn f() { if c\n    { } }", Outcome::Records(0)),
        ("fn f() { while c // note\n    { } }", Outcome::Records(0)),
        ("fn f() { for x in xs { } }", Outcome::Records(0)),
        ("fn f() { match x { _ => 0 } }", Outcome::Records(0)),
        ("struct S where FLAG { value: u256 }", Outcome::Records(0)),
    ];
    let mut parser = new_parser();
    let mut rows = Vec::new();
    let mut failures = 0;
    for (source, expected) in cases {
        let from_parser = parser_outcome(source);
        let from_grammar = tree_sitter_outcome(&mut parser, source);
        let ok = from_parser == *expected && from_grammar == *expected;
        failures += usize::from(!ok);
        rows.push(format!(
            "{} {source:?}: parser {from_parser:?}, tree-sitter {from_grammar:?}, expected {expected:?}",
            if ok { "ok      " } else { "MISMATCH" },
        ));
    }
    assert_eq!(failures, 0, "\n{}", rows.join("\n"));
}

#[test]
fn tree_sitter_agrees_on_computed_type_receivers() {
    let mut parser = new_parser();
    for (expr, valid) in [
        ("(lift()::First)::make()", true),
        ("((lift(), A))::make()", true),
        ("([lift()::First; 2])::make()", true),
        ("(ref *lift())::make()", true),
        (
            "((if cond { A } else { B }, match x { _ => A }))::make()",
            true,
        ),
        ("lift<Choice>()::First", true),
        ("lift<Choice>()<u256>::make()", true),
        ("(lift<Choice>())::First", true),
        ("(if cond { A } else { B })::make()", true),
        ("(match x { _ => A })::make()", true),
        ("(x + 1)::make()", false),
        ("(42)::make()", false),
    ] {
        let source = format!("fn f() {{ {expr} }}");
        let (_, errors) = parse_source_file(&source, RecoveryMode::Recover);
        assert_eq!(errors.is_empty(), valid, "compiler: {source}: {errors:?}");
        let errors = parse_errors(&mut parser, &source);
        assert_eq!(
            errors.is_empty(),
            valid,
            "tree-sitter: {source}: {errors:?}"
        );
    }
}

#[test]
fn tree_sitter_parses_kind_and_conditional_arguments() {
    let mut parser = new_parser();
    for source in [
        "fn f(_ h: Type<* -> *>) {}",
        "fn f(_ h: Type<*>) {}",
        "fn f(_ h: Type<(* -> *) -> * -> *>) {}",
        "fn f(_ h: Option<*u8>) {}",
        "type WrappedCond = Leaf<if BIG { u256 } else { u64 }>",
        "type Wrapped = Leaf<if A && B { u256 } else { u64 }>",
        "type Wrapped = Leaf<if check(Box<{1}>::FLAG) && B { u256 } else { u64 }>",
        "type Wrapped = Outer<Leaf<if Box<{1}>::FLAG && B { u256 } else { u64 }>>",
        "type Wrapped = Outer<Leaf<if Box<if C { u8 } else { u16 }>::FLAG && B { u256 } else { u64 }>>",
        "type Wrapped = Outer<Leaf<if C { u8 } else if Box<if D { u8 } else { u16 }>::FLAG { u256 } else { u64 }>>",
        "type Wrapped = Outer<Leaf<if a < b && B { u256 } else { u64 }>>",
        "type WrappedOr = Leaf<if A || B { u256 } else { u64 }>",
        "type WrappedLt = Leaf<if A < B { u256 } else { u64 }>",
        "type WrappedGt = Leaf<if A > B { u256 } else { u64 }>",
        "type WrappedNested = Leaf<if Box<T>::FLAG { u256 } else if A && B { u128 } else { u64 }>",
        "type WrappedShift = Leaf<if A << 2 <= B { u256 } else { u64 }>",
        "type WrappedMatch = Leaf<match X { 0 => u8, _ => u16 }>",
        "type Nested = Outer<Leaf<match X { 0 => u8, _ => u16 }>>",
    ] {
        let tree = parser.parse(source, None).unwrap();
        let root = tree.root_node();
        assert!(!root.has_error(), "{source}: {}", root.to_sexp());
        assert_eq!(
            root.to_sexp().contains("kind_generic_arg"),
            source.contains("Type<"),
            "{source}"
        );
    }
}

#[test]
fn tree_sitter_keeps_comparisons_before_control_flow_bodies() {
    let mut parser = new_parser();
    for (source, comparisons) in [
        ("fn f() { if a < b { } }", 1),
        ("fn f() { if a < b { }\nif a > b { } }", 2),
        ("fn f() { match a < b { _ => 0 } }", 1),
    ] {
        let tree = parser.parse(source, None).unwrap();
        let root = tree.root_node();
        let sexp = root.to_sexp();
        assert!(!root.has_error(), "{source}: {sexp}");
        assert_eq!(
            sexp.matches("binary_expression").count(),
            comparisons,
            "{source}: {sexp}"
        );
        assert!(!sexp.contains("generic_arg_list"), "{source}: {sexp}");
    }
}

#[test]
fn tree_sitter_parses_computed_pattern_paths() {
    let mut parser = new_parser();
    for source in [
        r#"fn f() {
    let pick(1)::Pair { a, b } = value
    match value {
        (if true { Choice } else { Choice })::One => 1,
        pick(1)::One => 2,
        pick(1)::Pair(x, y) => x,
        Choice::Pair(x, ..) => pick(x),
        ((x, y), Some(z)) => y,
        name => name,
    }
}"#,
        include_str!("../../uitest/fixtures/ty_check/const_eval/ctfe_computed_receiver.fe"),
    ] {
        let errors = parse_errors(&mut parser, source);
        assert!(errors.is_empty(), "{}", errors.join("\n"));
    }
}

#[test]
fn contextual_identifiers_in_kind_expressions() {
    let source = "trait D<kind Fn, P: (Fn)> {}\ntrait E<kind FnMut, P: * -> FnMut> {}\ntrait F<kind Fn, P: (Fn) -> Constraint> {}\n";
    let (_, errors) = parse_source_file(source, RecoveryMode::Recover);
    assert!(errors.is_empty(), "{errors:?}");
    let errors = parse_errors(&mut new_parser(), source);
    assert!(errors.is_empty(), "{errors:?}");
}

#[test]
fn tree_sitter_parses_kind_generic_params_and_ordinary_kind_params() {
    let mut parser = new_parser();
    let cases = [
        (
            "fn_kind_domain",
            "trait D<kind Fn, P: Fn -> Constraint> {}\n",
        ),
        (
            "fn_mut_kind_domain",
            "trait D<kind FnMut, P: FnMut -> Constraint> {}\n",
        ),
        (
            "kind_param_and_arrow_bound",
            "trait D<kind K, P: K -> Constraint> {\n    fn probe<X: (K)>()\n}\n",
        ),
        (
            "impl_kind_param",
            "impl<kind K, P: K -> Constraint> D<P> for Forward {}\n",
        ),
        (
            "ordinary_param_named_kind",
            "struct Boxed<kind, T> {\n    x: kind,\n    y: T,\n}\n",
        ),
        (
            "ordinary_param_named_kind_with_default",
            "fn f<kind = u8>(_ x: kind) -> kind {\n    x\n}\n",
        ),
        (
            "ordinary_closure_parameter_named_kind",
            "fn f() -> u8 {\n    let id = |kind: u8| kind\n    id(1)\n}\n",
        ),
    ];
    for (name, source) in cases {
        let errors = parse_errors(&mut parser, source);
        assert!(
            errors.is_empty(),
            "unexpected tree-sitter parse errors for {name}:\n{}",
            errors.join("\n"),
        );
    }
}

#[test]
fn tree_sitter_agrees_on_carry_modifiers_and_identifiers() {
    let source = r#"fn carry(carry: u256) {
    carry()
    struct AfterCall {}
    carry // still an expression
    enum AfterName { Empty }
    let _ = carry::make().carry
    let _ = quote { carry }
    let _ = quote {
        carry struct ${name} { carry: u256 }
        pub carry enum Generated { Empty }
    }
}
pub carry struct Ticket<T: ?core::marker::Droppable + Copy> { carry: T }
carry enum Choice<T> where T: ?Droppable { Empty }
"#;
    let (_, errors) = parse_source_file(source, RecoveryMode::Recover);
    assert!(errors.is_empty(), "{errors:?}");

    let mut parser = new_parser();
    let tree = parser.parse(source, None).unwrap();
    let root = tree.root_node();
    assert!(!root.has_error(), "{}", root.to_sexp());

    let function = root.named_child(0).unwrap();
    let body = function.child_by_field_name("body").unwrap();
    let mut cursor = body.walk();
    let statements: Vec<_> = body
        .named_children(&mut cursor)
        .filter(|node| !node.is_extra())
        .collect();
    assert_eq!(statements[0].kind(), "expression_statement");
    assert_eq!(
        statements[0].named_child(0).unwrap().kind(),
        "call_expression"
    );
    assert_eq!(statements[1].kind(), "struct_definition");
    assert_eq!(statements[1].child(0).unwrap().kind(), "struct");
    assert_eq!(statements[2].kind(), "expression_statement");
    assert_eq!(statements[2].named_child(0).unwrap().kind(), "identifier");
    assert_eq!(statements[3].kind(), "enum_definition");
    assert_eq!(statements[3].child(0).unwrap().kind(), "enum");

    let structure = root.named_child(1).unwrap();
    assert_eq!(structure.kind(), "struct_definition");
    assert_eq!(structure.child(1).unwrap().kind(), "carry");
    let enumeration = root.named_child(2).unwrap();
    assert_eq!(enumeration.kind(), "enum_definition");
    assert_eq!(enumeration.child(0).unwrap().kind(), "carry");
}

#[test]
fn tree_sitter_agrees_on_default_bounds_headers() {
    let mut parser = new_parser();
    for (source, accepted) in [
        ("#![default_bounds()]\nfn f() {}", true),
        ("#![default_bounds()]", true),
        ("#![default_bounds()]\rfn f() {}", true),
        ("#![default_bounds()]\r\nfn f() {}", true),
        ("#![default_bounds()] // comment\rfn f() {}", true),
        ("#![default_bounds()] /// doc\nfn f() {}", false),
        ("#![default_bounds()]\n/// doc\nfn f() {}", true),
        ("#![default_bounds(core::marker::Droppable)] // end", true),
        ("#![default_bounds()] fn f() {}", false),
        (
            "#![default_bounds(core::marker::Droppable)] fn f() {}",
            false,
        ),
        ("#![first] #![second]", false),
        ("#![first]\n#![second]\nfn f() {}", true),
        ("mod m { #![first] }", false),
        (
            "#![default_bounds(core::marker::Droppable, core::marker::Clearable)]\nfn f<T: ?Droppable + ?Clearable>() {}",
            true,
        ),
        (
            "#![default_bounds(\n    ingot :: marker :: FnOnce,\n)]\nfn f() {}",
            true,
        ),
        (
            "mod m {\n    #![default_bounds(core::default_bounds)]\n}",
            true,
        ),
        ("#![default_bounds::tag(42)]\nfn f() {}", true),
        ("#![default_bounds_extra(42)]\nfn f() {}", true),
        ("#![other::default_bounds(42)]\nfn f() {}", true),
        ("#[default_bounds(42)]\nfn default_bounds() {}", true),
        ("#![default_bounds]\nfn f() {}", false),
        ("#![default_bounds = true]\nfn f() {}", false),
        ("#![default_bounds(42)]\nfn f() {}", false),
        (
            "#![default_bounds(core::marker::Droppable<T>)]\nfn f() {}",
            false,
        ),
        ("#![default_bounds(core::marker::*)]\nfn f() {}", false),
        (
            "#![default_bounds(core::marker::Droppable = true)]\nfn f() {}",
            false,
        ),
        (
            "#![default_bounds(make_marker()::Droppable)]\nfn f() {}",
            false,
        ),
        ("#![default_bounds(Self::Marker)]\nfn f() {}", false),
        ("#![default_bounds(core::ingot)]\nfn f() {}", false),
        ("#![default_bounds(_)]\nfn f() {}", false),
        ("#![default_bounds(First\nSecond)]\nfn f() {}", false),
        (
            "pub mod generated = quote { pub mod nested { #![default_bounds(core::${marker})]\npub const VALUE: u256 = 1\n} }",
            false,
        ),
    ] {
        let (_, errors) = parse_source_file(source, RecoveryMode::Recover);
        assert_eq!(errors.is_empty(), accepted, "{source}\n{errors:?}");
        let errors = parse_errors(&mut parser, source);
        assert_eq!(errors.is_empty(), accepted, "{source}\n{errors:?}");
    }
}

#[test]
fn tree_sitter_agrees_on_default_bound_suppression() {
    let mut parser = new_parser();
    for (source, accepted) in [
        ("fn f<T: ?Droppable + Copy>() where T: ?Marker {}", true),
        ("trait Container { type Out: ?Droppable }", true),
        ("fn f<F: ?Fn(u8) -> u8>() {}", true),
        ("fn f<F: FnOnce(own u8) -> u8>() {}", true),
        ("fn f<F: ?FnOnce(own u8) -> u8>() {}", true),
        ("struct FnOnce { value: u8 }", true),
        ("fn f<T: ?>() {}", false),
        ("fn f<T: ?mut Droppable>() {}", false),
        ("fn f<T: mut? ?Droppable>() {}", false),
        ("fn f<T: ?*>() {}", false),
    ] {
        let (_, errors) = parse_source_file(source, RecoveryMode::Recover);
        assert_eq!(errors.is_empty(), accepted, "{source}\n{errors:?}");
        let errors = parse_errors(&mut parser, source);
        assert_eq!(errors.is_empty(), accepted, "{source}\n{errors:?}");
    }
}

#[test]
fn a_named_kind_requires_its_arrow_on_the_same_line() {
    let mut parser = new_parser();
    for (source, accepted) in [
        ("trait T<kind K, F: K->*> {}", true),
        ("trait T<kind K, F:\n K \t-> *> {}", true),
        ("trait T<F: Display> {}", true),
        ("trait T<kind K, F: K\n -> *> {}", false),
        ("trait T<kind Fn, F: Fn\n -> *> {}", false),
        ("trait T<kind FnMut, F: FnMut\n -> *> {}", false),
        ("trait T<F: Constraint\n -> *> {}", false),
        ("trait T<kind K, F: K // comment\n -> *> {}", false),
        ("trait T<kind K, F: K /* comment */ -> *> {}", false),
        ("trait T<kind K, F: K\n /* comment */ -> *> {}", false),
        ("trait T<kind K, F: K\r-> *> {}", false),
        ("trait T<kind K, F: K ->\n*> {}", false),
        ("trait T<kind K, F: K ->\r*> {}", false),
        ("trait T<kind K, F: K -> // comment\n*> {}", false),
        ("trait T<kind K, F: K -> /* comment */ *> {}", false),
        ("trait T<kind K, F: K -> K ->\n*> {}", false),
        ("trait T<kind K, F: K ->\t(K -> *)> {}", true),
        ("trait T<kind K, F: (K) -> (* -> K)> {}", true),
        ("trait T<kind K, F: *\n-> K> {}", false),
        ("trait T<kind K, F: * ->\nK> {}", false),
        ("trait T<kind K, F: K -> * ->\nK> {}", false),
        ("trait T<kind K, F: K -> (\nK)> {}", false),
        ("trait T<kind K, F: (K\n) -> *> {}", false),
        ("trait T<kind K, F: (/* gap */ K)> {}", false),
        ("trait T<kind K, F: (K /* gap */)> {}", false),
        ("trait T<kind K, F: (K) /* gap */ -> *> {}", false),
        ("trait T<kind K, F: * /* gap */ -> K> {}", false),
        ("trait T<kind K, F: K -> (K) // done\n> {}", true),
        ("trait T<kind K, F: (K) ->\n*> {}", false),
        ("fn f(_ x: Type<Constraint ->\n*>) {}", false),
        ("fn f(_ x: Type<(* -> K\n)>) {}", false),
        ("fn f(_ x: Type<(* -> K /* gap */)>) {}", false),
        ("fn f(_ x: Type<(\n* -> K)>) {}", false),
    ] {
        let (_, errors) = parse_source_file(source, RecoveryMode::Recover);
        assert_eq!(errors.is_empty(), accepted, "{source}\n{errors:?}");
        let errors = parse_errors(&mut parser, source);
        assert_eq!(errors.is_empty(), accepted, "{source}\n{errors:?}");
    }
}

#[test]
fn named_kind_arrow_bounds_and_generic_arguments_are_distinct() {
    let mut parser = new_parser();
    for (source, accepted) in [
        // Named arrows are valid type bounds when the arrow stays on the line.
        ("trait T<kind K, F: K -> *> {}", true),
        // The generic argument parser accepts structural kinds and the
        // built-in kind arrows, but treats another name as a type.
        ("fn f(_ x: Type<* -> *>) {}", true),
        ("fn f(_ x: Type<Constraint -> *>) {}", true),
        ("fn f(_ x: Type<shape -> *>) {}", true),
        ("fn f(_ x: Type<(shape) -> *>) {}", true),
        ("fn f(_ x: Type<* -> shape>) {}", true),
        ("fn f(_ x: Type<shape\n-> *>) {}", false),
        ("fn f(_ x: Type<shaped -> *>) {}", false),
        ("fn f(_ x: A<shape>) {}", true),
        ("fn f(_ x: Type<(Constraint) -> *>) {}", true),
        ("fn f(_ x: Type<((Constraint)) -> *>) {}", true),
        ("fn f(_ x: Type<(Constraint)>) {}", true),
        ("fn f(_ x: Type<(*u8)>) {}", true),
        ("fn f(_ x: Type<((u8))>) {}", true),
        ("fn f(_ x: Type<(Constraint -> *)>) {}", true),
        ("fn f(_ x: Type<K -> *>) {}", false),
        ("fn f(_ x: Type<(K -> *)>) {}", false),
    ] {
        let (_, errors) = parse_source_file(source, RecoveryMode::Recover);
        assert_eq!(errors.is_empty(), accepted, "{source}\n{errors:?}");
        let errors = parse_errors(&mut parser, source);
        assert_eq!(errors.is_empty(), accepted, "{source}\n{errors:?}");
    }
}

#[test]
fn kind_names_follow_the_compiler_identifier_rule() {
    let mut parser = new_parser();
    for (name, accepted) in [
        ("_", false),
        ("fn", false),
        ("Self", false),
        ("static_assert", false),
        ("_K", true),
        ("FnMut", true),
        ("static_assertion", true),
    ] {
        for source in [
            format!("trait T<kind {name}> {{}}"),
            format!("trait T<P: {name} -> *> {{}}"),
            format!("trait T<P: * -> {name}> {{}}"),
        ] {
            let (_, errors) = parse_source_file(&source, RecoveryMode::Recover);
            assert_eq!(errors.is_empty(), accepted, "{source}\n{errors:?}");
            let errors = parse_errors(&mut parser, &source);
            assert_eq!(errors.is_empty(), accepted, "{source}\n{errors:?}");
        }
    }
}

#[test]
fn kind_binder_requires_contextual_keyword() {
    let source = "trait Example<bogus K, P: K -> Constraint> { fn probe() }";
    assert!(
        !parse_source_file(source, RecoveryMode::Recover)
            .1
            .is_empty()
    );
    assert!(!parse_errors(&mut new_parser(), source).is_empty());
}

#[test]
fn carry_requires_a_complete_item_keyword() {
    let mut parser = new_parser();
    for source in [
        "carry structenum Example {}",
        "carry struenum Example {}",
        "carry enumstruct Example {}",
    ] {
        let (_, errors) = parse_source_file(source, RecoveryMode::Recover);
        assert!(!errors.is_empty(), "{source}");
        let tree = parser.parse(source, None).unwrap();
        let root = tree.root_node();
        assert!(root.has_error(), "{source}");
        let first = root.descendant_for_byte_range(0, 5).unwrap();
        assert_ne!(first.kind(), "carry", "{source}\n{}", root.to_sexp());
    }
}

#[test]
fn callable_bounds_share_the_path_prefix_rules() {
    let mut parser = new_parser();
    for name in ["Fn", "FnMut", "FnOnce"] {
        for prefix in ["", "mut ", "mut? ", "?", "?mut ", "mut? ?"] {
            let bound = format!("{prefix}{name}(own u256) -> u256");
            let expected = !matches!(prefix, "?mut " | "mut? ?");
            for source in [
                format!("fn f<F: {bound}>() {{}}"),
                format!("fn f<F>() where F: {bound} {{}}"),
                format!("trait Item {{ type Out: {bound} }}"),
            ] {
                let (_, errors) = parse_source_file(&source, RecoveryMode::Recover);
                assert_eq!(errors.is_empty(), expected, "{source}\n{errors:?}");
                let errors = parse_errors(&mut parser, &source);
                assert_eq!(errors.is_empty(), expected, "{source}\n{errors:?}");
            }
        }
    }
}
