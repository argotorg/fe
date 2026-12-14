// Compiled inside the pinned Fe Lean exporter so root functions use the very
// same normalized-body translator and primitive semantics as contract exports.
use super::*;

pub fn export_tests<'db>(
    db: &'db dyn SpannedHirAnalysisDb,
    tests: &[hir::hir_def::Func<'db>],
) -> Result<
    (
        String,
        Vec<(String, String)>,
        FxHashSet<hir::hir_def::TopLevelMod<'db>>,
    ),
    Unsupported,
> {
    let root = |func| identity_semantic_instance_key(db, BodyOwner::Func(func, None));
    let first = tests
        .first()
        .ok_or_else(|| Unsupported("no #[test] functions".into()))?;
    let mut module = Module {
        db,
        spans: db,
        root: SemanticInstance::new(db, root(*first)),
        taken: PRELUDE.iter().map(|s| s.to_string()).collect(),
        names: Default::default(),
        nevers: Default::default(),
        lenses: Default::default(),
        lens: None,
        open: vec![],
        members: vec![],
        layouts: vec![],
        bodies: Default::default(),
        defs: vec![],
        embedded: Default::default(),
        folded: vec![],
        checks: vec![],
        refs: vec![],
        halts: Default::default(),
        lanes: Default::default(),
    };
    let mut entries = Vec::new();
    for &test in tests {
        let name = test.name(db).to_opt().unwrap().data(db).to_string();
        if !ItemKind::from(test).attrs(db).is_some_and(|attrs| {
            attrs.has_marker_attr(db, "test")
                || attrs.get_attr(db, "test").is_some_and(|a| {
                    !a.args.is_empty()
                        && a.args.iter().all(|arg| {
                            !arg.has_value
                                && arg
                                    .key
                                    .to_opt()
                                    .and_then(|p| p.as_ident(db))
                                    .is_some_and(|k| {
                                        matches!(k.data(db).as_str(), "lean" | "sym")
                                    })
                        })
                })
        }) {
            return Err(Unsupported(format!("{name}: unsupported test attribute")));
        }
        let entry = module.instance(root(test), Carriers::default())?;
        entries.push((name, entry));
    }
    if !module.folded.is_empty() || !module.embedded.is_empty() {
        return Err(Unsupported(
            "test requires an unmodeled constant or embedded contract".into(),
        ));
    }
    let modules = module
        .names
        .keys()
        .map(|(key, _)| key.owner(db).scope().top_mod(db))
        .collect();
    let mut text = String::from(
        "import TestSupport\nopen Ethereum Ethereum.EVM Fe Fe.EVM\nnamespace FeTests\nset_option linter.unusedVariables false\n",
    );
    for layout in module.layouts {
        writeln!(text, "{}\n", resolve(&layout.text, &module.taken)).unwrap();
    }
    // Items are emitted dependency-first; recursive groups and continuation
    // helpers share an item. Only callers of a test-host operation change monad.
    let mut symbolic = FxHashSet::from_iter(["FeTest.draw".to_owned(), "FeTest.assume".to_owned()]);
    for item in module.defs {
        if item.refs.iter().any(|r| symbolic.contains(r)) {
            symbolic.extend(item.names);
            text.push_str("\nsection\nlocal notation \"FeM\" => FeTest.Run\n");
            text.push_str(&resolve(&item.text, &module.taken));
            text.push_str("\nend\n");
        } else {
            text.push_str(&resolve(&item.text, &module.taken));
        }
    }
    for (name, value) in module.checks {
        writeln!(text, "example : {name} = pure {value} := rfl").unwrap();
    }
    for (_, entry) in &mut entries {
        if !symbolic.contains(entry) {
            *entry = format!("(FeTest.liftFe {entry})");
        }
    }
    text.push_str("\nend FeTests\n");
    Ok((text, entries, modules))
}
