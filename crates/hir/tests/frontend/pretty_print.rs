use dir_test::{Fixture, dir_test};
use fe_hir::hir_def::{
    GenericParam, GenericParamOwner, KindBound, LitKind, Partial, StringId, TypeBound,
    WhereClauseOwner,
};
use fe_hir::lower::map_file_to_mod;
use fe_hir::test_db::HirAnalysisTestDb;
use parser::{
    RecoveryMode, SyntaxNode,
    ast::{self, prelude::AstNode},
    parse_source_file,
};
use test_utils::snap_test;

/// Tests HIR pretty-printing by emitting all items and snapshotting the output.
/// Roundtrips are skipped because contracts desugar into helper modules.
#[dir_test(
    dir: "$CARGO_MANIFEST_DIR/test_files/pretty_print",
    glob: "**/*.fe"
)]
fn hir_pretty_print(fixture: Fixture<&str>) {
    let mut db = HirAnalysisTestDb::default();
    let file = db.new_stand_alone(fixture.path().into(), fixture.content());
    let top_mod = map_file_to_mod(&db, file);

    let output = top_mod.pretty_print(&db);

    snap_test!(output, fixture.path());
}

#[test]
fn string_literal_printing_roundtrips_decoded_values() {
    for (spelling, value, canonical) in [
        (r#""""#, "", r#""""#),
        (r#""\"\\\n\r\t""#, "\"\\\n\r\t", r#""\"\\\n\r\t""#),
        (r#""\\n""#, "\\n", r#""\\n""#),
        (r#""tail\\""#, "tail\\", r#""tail\\""#),
        (r#""'é🦀""#, "'é🦀", r#""'é🦀""#),
        ("\"e\u{301}\"", "e\u{301}", "\"e\u{301}\""),
        (
            "\"first\nsecond\r\t\"",
            "first\nsecond\r\t",
            r#""first\nsecond\r\t""#,
        ),
        ("\"\0\u{1b}\u{85}\"", "\0\u{1b}\u{85}", "\"\0\u{1b}\u{85}\""),
    ] {
        let mut db = HirAnalysisTestDb::default();
        let literal = LitKind::String(StringId::from_str(&db, value));
        assert_eq!(literal.pretty_print(&db), canonical);

        // Exercise the expression, pattern and attribute callers of the printer.
        let source = format!(
            "#[example(value = {spelling})]\nfn literals() {{\nlet text = {spelling}\nmatch text {{\n{spelling} => (),\n_ => (),\n}}\n}}"
        );
        let (_, errors) = parse_source_file(&source, RecoveryMode::Recover);
        assert!(errors.is_empty(), "{source:?}: {errors:?}");
        let file = db.new_stand_alone("string_roundtrip.fe".into(), &source);
        let printed = map_file_to_mod(&db, file).pretty_print(&db);
        let (green, errors) = parse_source_file(&printed, RecoveryMode::Recover);
        assert!(errors.is_empty(), "{printed:?}: {errors:?}");
        let values: Vec<_> = SyntaxNode::new_root(green)
            .descendants()
            .filter_map(ast::Lit::cast)
            .filter_map(|lit| match lit.kind() {
                ast::LitKind::String(string) => Some(string.value().unwrap()),
                _ => None,
            })
            .collect();
        assert_eq!(values, [value; 3], "{printed:?}");
        assert_eq!(printed.matches(canonical).count(), 3, "{printed:?}");
    }
}

#[test]
fn byte_literal_printing_roundtrips_every_byte() {
    let db = HirAnalysisTestDb::default();
    for byte in 0..=u8::MAX {
        let printed = LitKind::Byte(byte).pretty_print(&db);
        let source = format!("fn literal() {{ let byte = {printed} }}");
        let (green, errors) = parse_source_file(&source, RecoveryMode::Recover);
        assert!(errors.is_empty(), "{source:?}: {errors:?}");
        let values: Vec<_> = SyntaxNode::new_root(green)
            .descendants()
            .filter_map(ast::Lit::cast)
            .filter_map(|lit| match lit.kind() {
                ast::LitKind::Byte(lit) => Some(lit.value().unwrap()),
                _ => None,
            })
            .collect();
        assert_eq!(values, [byte], "{printed}");
    }
    assert_eq!(LitKind::Byte(b'a').pretty_print(&db), "b'a'");
    assert_eq!(LitKind::Byte(b'\'').pretty_print(&db), r"b'\''");
    assert_eq!(LitKind::Byte(0).pretty_print(&db), r"b'\x00'");
}

#[test]
fn kind_binders_keep_their_source_positions() {
    // Preserve even a misplaced binder so the printed header shows the error.
    let source = "trait Leading<kind K, kind L, A, B> {}
trait Mixed<A, kind K, B, kind L> {}
";
    let mut db = HirAnalysisTestDb::default();
    let file = db.new_stand_alone("kind_positions.fe".into(), source);
    let printed = map_file_to_mod(&db, file).pretty_print(&db);
    assert!(
        printed.contains("Leading<kind K, kind L, A, B>"),
        "{printed}"
    );
    assert!(printed.contains("Mixed<A, kind K, B, kind L>"), "{printed}");
}

#[test]
fn standalone_constraint_kind_roundtrips() {
    let source = "trait Constraint {}
struct Goal<G: (Constraint)> {}
struct TraitBound<G: Constraint> {}
struct GivesConstraint<G: * -> Constraint> {}
struct TakesConstraint<G: Constraint -> *> {}
";
    let mut db = HirAnalysisTestDb::default();
    let file = db.new_stand_alone("constraint_bounds.fe".into(), source);
    let module = map_file_to_mod(&db, file);
    db.assert_no_diags(module);
    let printed = module.pretty_print(&db);
    for expected in [
        "Goal<G: (Constraint)>",
        "TraitBound<G: Constraint>",
        "GivesConstraint<G: * -> Constraint>",
        "TakesConstraint<G: Constraint -> *>",
    ] {
        assert!(printed.contains(expected), "{printed}");
    }

    let (green, errors) = parse_source_file(&printed, RecoveryMode::Recover);
    assert!(errors.is_empty(), "{printed}: {errors:?}");
    let bounds: Vec<_> = SyntaxNode::new_root(green)
        .descendants()
        .filter_map(ast::TypeBound::cast)
        .collect();
    assert_eq!(bounds.len(), 4, "{printed}");
    assert!(
        bounds[0]
            .kind_bound()
            .unwrap()
            .mono()
            .unwrap()
            .is_constraint()
    );
    assert!(bounds[1].trait_bound().is_some());
    let gives = bounds[2].kind_bound().unwrap().abs().unwrap();
    assert!(!gives.lhs().unwrap().mono().unwrap().is_constraint());
    assert!(gives.rhs().unwrap().mono().unwrap().is_constraint());
    let takes = bounds[3].kind_bound().unwrap().abs().unwrap();
    assert!(takes.lhs().unwrap().mono().unwrap().is_constraint());
    assert!(!takes.rhs().unwrap().mono().unwrap().is_constraint());
    let roundtrip = db.new_stand_alone("constraint_bounds_roundtrip.fe".into(), &printed);
    db.assert_no_diags(map_file_to_mod(&db, roundtrip));
}

#[test]
fn kind_bound_arrow_printing_roundtrips_associativity() {
    fn first_param_kind(source: &str) -> KindBound {
        let (_, errors) = parse_source_file(source, RecoveryMode::Recover);
        assert!(errors.is_empty(), "{source:?}: {errors:?}");
        let mut db = HirAnalysisTestDb::default();
        let file = db.new_stand_alone("kind_roundtrip.fe".into(), source);
        let top_mod = map_file_to_mod(&db, file);
        let func = *top_mod.all_funcs(&db).first().expect("expected func");
        for param in GenericParamOwner::Func(func).params(&db) {
            if let GenericParam::Type(ty_param) = param.param {
                for bound in &ty_param.bounds {
                    if let TypeBound::Kind(Partial::Present(kb)) = bound {
                        return kb.clone();
                    }
                }
            }
        }
        for (_, pred) in WhereClauseOwner::Func(func)
            .clause(&db)
            .id
            .type_predicates(&db)
        {
            for bound in &pred.bounds {
                if let TypeBound::Kind(Partial::Present(kb)) = bound {
                    return kb.clone();
                }
            }
        }
        panic!("expected kind bound in {source:?}");
    }

    let arrow = |lhs: KindBound, rhs: KindBound| {
        KindBound::Abs(
            Partial::Present(Box::new(lhs)),
            Partial::Present(Box::new(rhs)),
        )
    };

    let right_expected = arrow(KindBound::Mono, arrow(KindBound::Mono, KindBound::Mono));
    let left_expected = arrow(arrow(KindBound::Mono, KindBound::Mono), KindBound::Mono);
    let nested_expected = arrow(
        arrow(arrow(KindBound::Mono, KindBound::Mono), KindBound::Mono),
        arrow(arrow(KindBound::Mono, KindBound::Mono), KindBound::Mono),
    );

    for (source, expected_kind, expected_substring) in [
        (
            "fn right<F: * -> * -> *>() {}",
            &right_expected,
            "* -> * -> *",
        ),
        (
            "fn left<F: (* -> *) -> *>() {}",
            &left_expected,
            "(* -> *) -> *",
        ),
        (
            "fn nested<F: ((* -> *) -> *) -> (* -> *) -> *>() {}",
            &nested_expected,
            "((* -> *) -> *) -> (* -> *) -> *",
        ),
        (
            "fn where_left<F>() where F: (* -> *) -> * {}",
            &left_expected,
            "(* -> *) -> *",
        ),
    ] {
        let mut db = HirAnalysisTestDb::default();
        let file = db.new_stand_alone("kind_src.fe".into(), source);
        let printed = map_file_to_mod(&db, file).pretty_print(&db);
        assert!(
            printed.contains(expected_substring),
            "expected {expected_substring:?} in {printed:?}"
        );
        let original = first_param_kind(source);
        assert_eq!(&original, expected_kind, "{source}");
        let reparsed = first_param_kind(&printed);
        assert_eq!(reparsed, original, "printed: {printed:?}");
    }
}
