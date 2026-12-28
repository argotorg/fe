use common::diagnostics::SpanKind;
use fe_hir::{
    hir_def::{Attr, ItemKind, Struct, TopLevelMod},
    span::LazySpan,
    test_db::HirAnalysisTestDb,
};

fn find_struct<'db>(
    db: &'db HirAnalysisTestDb,
    top_mod: TopLevelMod<'db>,
    name: &str,
) -> Struct<'db> {
    top_mod
        .all_structs(db)
        .iter()
        .copied()
        .find(|struct_| {
            struct_
                .name(db)
                .to_opt()
                .is_some_and(|ident| ident.data(db) == name)
        })
        .unwrap_or_else(|| panic!("missing struct `{name}`"))
}

fn source_text(db: &HirAnalysisTestDb, source: &str, span: &impl LazySpan) -> String {
    let span = span.resolve(db).expect("source span should resolve");
    assert_eq!(span.kind, SpanKind::Original);
    let start = usize::from(span.range.start());
    let end = usize::from(span.range.end());
    source[start..end].to_string()
}

fn retained_source_idx(db: &HirAnalysisTestDb, struct_: Struct<'_>) -> Option<usize> {
    let attrs = ItemKind::Struct(struct_).attrs(db)?;
    attrs.data(db).iter().find_map(|attr| match attr {
        Attr::Normal(normal)
            if normal
                .path
                .to_opt()
                .and_then(|path| path.as_ident(db))
                .is_some_and(|ident| ident.data(db) == "retained") =>
        {
            normal.source_idx
        }
        Attr::Normal(_) | Attr::DocComment(_) => None,
    })
}

#[test]
fn source_origins_preserve_indices_and_resolve_desugared_syntax() {
    let source = r#"
#[retained]
struct Plain { pub first: u256, pub second: bool }

#[event]
#[retained]
struct Notice { pub id: u256 }

msg NoticeMsg {
    #[selector = 1]
    Empty,
    #[selector = 2]
    #[retained]
    Read { ignored: u256, value: u256 },
}
"#;
    let mut db = HirAnalysisTestDb::default();
    let file = db.new_stand_alone("source_origins.fe".into(), source);
    let (top_mod, _) = db.top_mod(file);

    let plain = find_struct(&db, top_mod, "Plain");
    assert_eq!(retained_source_idx(&db, plain), Some(0));
    assert!(source_text(&db, source, &plain.span().source()).contains("struct Plain"));
    assert_eq!(
        source_text(&db, source, &plain.span().source_attributes().attr(0)),
        "#[retained]"
    );
    assert_eq!(
        source_text(&db, source, &plain.span().source_field(1)),
        "pub second: bool"
    );
    assert!(plain.span().source_field(2).resolve(&db).is_none());

    let event = find_struct(&db, top_mod, "Notice");
    assert_eq!(retained_source_idx(&db, event), Some(1));
    assert!(source_text(&db, source, &event.span().source()).contains("struct Notice"));
    assert_eq!(
        source_text(&db, source, &event.span().source_attributes().attr(1)),
        "#[retained]"
    );
    assert_eq!(
        source_text(&db, source, &event.span().source_field(0)),
        "pub id: u256"
    );

    let msg_variant = find_struct(&db, top_mod, "Read");
    assert_eq!(retained_source_idx(&db, msg_variant), Some(1));
    assert_eq!(
        source_text(&db, source, &msg_variant.span().source()),
        "Read"
    );
    assert_eq!(
        source_text(&db, source, &msg_variant.span().source_attributes().attr(1)),
        "#[retained]"
    );
    assert_eq!(
        source_text(&db, source, &msg_variant.span().source_field(1)),
        "value: u256"
    );
}
