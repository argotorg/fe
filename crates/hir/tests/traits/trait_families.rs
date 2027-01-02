use fe_hir::{
    analysis::ty::{
        const_ty::{ConstCanonEnv, ConstCanonMode, canonicalize_ty_for_mode},
        trait_resolution::PredicateListId,
        ty_def::{FamilyCon, Kind, TyBase, TyData, TyId},
    },
    hir_def::{ItemKind, TypeAlias},
    test_db::{HirAnalysisTestDb, initialize_test_analysis_pass},
};

fn canonical_alias_ty<'db>(db: &'db HirAnalysisTestDb, alias: TypeAlias<'db>) -> TyId<'db> {
    canonicalize_ty_for_mode(
        db,
        alias.ty(db),
        ConstCanonEnv::new(alias.scope(), PredicateListId::empty_list(db), None),
        ConstCanonMode::Identity,
    )
}

#[test]
fn substituted_trait_family_is_the_application_of_the_family() {
    let mut db = HirAnalysisTestDb::default();
    let file = db.new_stand_alone(
        "trait_families.fe".into(),
        r#"
trait Hash<Rhs = Self> {}
trait Display {}
trait Constraint {}
fn existing_bound<T: Constraint>() {}
struct Requirement<G: (Constraint)> {}
type ForField<P: * -> Constraint, T> = Requirement<P<T>>
type HashByte = ForField<trait Hash, u8>
type DisplayByte = ForField<trait Display, u8>
"#,
    );
    let (module, _) = db.top_mod(file);
    db.assert_no_diags(module);
    let def = module
        .children_non_nested(&db)
        .find_map(|item| match item {
            ItemKind::Trait(def) if def.name(&db).to_opt().unwrap().data(&db) == "Hash" => {
                Some(def)
            }
            _ => None,
        })
        .expect("test trait Hash");
    let hash = TyId::new(
        &db,
        TyData::TyBase(TyBase::TraitFamily(FamilyCon::form(
            &db,
            def,
            0,
            Vec::new(),
        ))),
    );

    let aliases = module.all_type_aliases(&db);
    let hash_byte = aliases[1].ty(&db).generic_args(&db)[0];
    let display_byte = aliases[2].ty(&db).generic_args(&db)[0];
    let applied = hash_byte.family_head(&db).unwrap_or_else(|| {
        panic!(
            "expected an applied family, got {}",
            hash_byte.pretty_print(&db)
        )
    });
    let (head, children) = hash_byte.decompose_ty_app(&db);
    assert_eq!(head, hash);
    assert_eq!(
        TyData::TyBase(TyBase::TraitFamily(applied)),
        *hash.data(&db)
    );
    assert_eq!(children.len(), 1);
    assert_eq!(children[0].pretty_print(&db), "u8");
    assert_eq!(hash_byte, TyId::app(&db, hash, children[0]));
    assert_eq!(applied.trait_(&db), def);
    assert_eq!(applied.written(&db), 0);
    assert!(applied.bindings(&db).is_empty());
    assert_eq!(*display_byte.kind(&db), Kind::Constraint);
    assert_ne!(hash_byte, display_byte);
}

#[test]
fn applied_family_parameters_match_like_type_constructor_parameters() {
    let header = "trait Eq {}\ntrait Display {}\nstruct Req<G: (Constraint)> {}\ntype ForField<P: * -> Constraint, T> = Req<P<T>>\ntrait Marker { const fn id() -> u256 }\n";
    let codes = |body: &str| {
        let mut db = HirAnalysisTestDb::default();
        let file = db.new_stand_alone("family_match.fe".into(), &format!("{header}{body}"));
        let (module, _) = db.top_mod(file);
        let mut passes = initialize_test_analysis_pass();
        passes
            .run_on_module(&db, module)
            .into_iter()
            .map(|diag| diag.to_complete(&db).error_code.to_string())
            .collect::<Vec<_>>()
    };

    // A generic implementation over `Req<P<T>>` overlaps the one for an
    // applied family it matches.
    let overlap = codes(
        "impl<P: * -> Constraint, T> Marker for Req<P<T>> { const fn id() -> u256 { 1 } }\n\
         impl Marker for ForField<trait Eq, u8> { const fn id() -> u256 { 2 } }\n",
    );
    assert!(overlap.iter().any(|code| code == "5-0001"), "{overlap:?}");
    // Different families do not overlap.
    assert_eq!(
        codes(
            "impl Marker for ForField<trait Eq, u8> { const fn id() -> u256 { 1 } }\n\
             impl Marker for ForField<trait Display, u8> { const fn id() -> u256 { 2 } }\n"
        ),
        Vec::<String>::new()
    );
    // A direct use finds the generic implementation.
    assert_eq!(
        codes(
            "impl<P: * -> Constraint, T> Marker for Req<P<T>> { const fn id() -> u256 { 5 } }\n\
             fn f() -> u256 { ForField<trait Eq, u8>::id() }\n"
        ),
        Vec::<String>::new()
    );
    // `P` and `T` are inferred from an applied family.
    assert_eq!(
        codes(
            "fn take<P: * -> Constraint, T>(_ r: Req<P<T>>) {}\n\
             fn call(r: ForField<trait Eq, u8>) { take(r) }\n"
        ),
        Vec::<String>::new()
    );
    // Two implementations that overlap cannot disagree about an associated type.
    let confusion = codes(
        "trait Assoc { type Out\n              fn make() -> Self::Out }\n\
         impl<P: * -> Constraint, T> Assoc for Req<P<T>> { type Out = u8\n                                                   fn make() -> u8 { 7 } }\n\
         impl Assoc for ForField<trait Eq, u8> { type Out = bool\n                                        fn make() -> bool { true } }\n\
         fn via_generic<P: * -> Constraint, T>() -> <Req<P<T>> as Assoc>::Out { Req<P<T>>::make() }\n\
         fn use_it() { let _x: bool = via_generic<trait Eq, u8>() }\n",
    );
    assert!(
        confusion.iter().any(|code| code == "5-0001"),
        "{confusion:?}"
    );
    assert!(
        !confusion.iter().any(|code| code == "16-0004"),
        "{confusion:?}"
    );
}

#[test]
fn two_spellings_of_one_goal_are_different_types() {
    let header = "trait Hash<Rhs = Self> {}\nstruct Req<G: (Constraint)> {}\nstruct Fam<P: * -> Constraint> {}\ntype ForField<P: * -> Constraint, T> = Req<P<T>>\ntrait Marker {}\n";
    let codes = |body: &str| {
        let mut db = HirAnalysisTestDb::default();
        let file = db.new_stand_alone("family_spellings.fe".into(), &format!("{header}{body}"));
        let (module, _) = db.top_mod(file);
        let mut passes = initialize_test_analysis_pass();
        passes
            .run_on_module(&db, module)
            .into_iter()
            .map(|diag| diag.to_complete(&db).error_code.to_string())
            .collect::<Vec<_>>()
    };

    // Both stand for `u8: Hash<u8>`, but the families differ.
    let mismatch =
        codes("fn f(_ x: own ForField<trait Hash, u8>) -> ForField<trait Hash<u8>, u8> { x }\n");
    assert!(mismatch.iter().any(|code| code == "8-0000"), "{mismatch:?}");
    // So an implementation for each does not overlap.
    assert_eq!(
        codes(
            "impl Marker for ForField<trait Hash, u8> {}\nimpl Marker for ForField<trait Hash<u8>, u8> {}\n"
        ),
        Vec::<String>::new()
    );
    // `P` is inferred as the family that was written: `take` returns it, and the
    // result is that family and not the other spelling.
    let take = "fn take<P: * -> Constraint, T>(_ r: Req<P<T>>) -> Fam<P> { Fam {} }\n";
    assert_eq!(
        codes(&format!(
            "{take}fn call(r: ForField<trait Hash, u8>) -> Fam<trait Hash> {{ take(r) }}\n"
        )),
        Vec::<String>::new()
    );
    let other = codes(&format!(
        "{take}fn call(r: ForField<trait Hash, u8>) -> Fam<trait Hash<u8>> {{ take(r) }}\n"
    ));
    assert!(other.iter().any(|code| code == "8-0000"), "{other:?}");
}

#[test]
fn ordinary_type_arguments_and_runtime_positions_keep_their_kinds() {
    for (code, source) in [
        (
            "2-0006",
            "trait Hash {}\nstruct Key<T> {}\nfn bad(_ key: Key<Hash>) {}",
        ),
        (
            "2-0006",
            "trait Hash {}\nfn ask<P: * -> Constraint>() {}\nfn bad() { ask<Hash>() }",
        ),
        ("3-0000", "fn bad<G: (Constraint)>(_ goal: G) {}"),
        (
            "3-0001",
            "struct Option<T> {}\nfn ask<P: * -> Constraint>() {}\nfn bad() { ask<Option>() }",
        ),
    ] {
        let codes = diagnostic_codes("wrong_family_kind.fe", source);
        assert_eq!(codes, [code], "{source}");
    }
}

#[test]
fn associated_bindings_are_order_independent() {
    let mut db = HirAnalysisTestDb::default();
    let file = db.new_stand_alone(
        "family_binding_order.fe".into(),
        r#"
trait HasParts {
    type Left
    type Right
}
struct Family<P: * -> Constraint> {}
struct Requirement<G: (Constraint)> {}
type ForField<P: * -> Constraint, T> = Requirement<P<T>>
type First = Family<trait HasParts<Left = u8, Right = u16>>
type Second = Family<trait HasParts<Right = u16, Left = u8>>
type FirstGoal = ForField<trait HasParts<Left = u8, Right = u16>, bool>
type SecondGoal = ForField<trait HasParts<Right = u16, Left = u8>, bool>
"#,
    );
    let (module, _) = db.top_mod(file);
    db.assert_no_diags(module);
    let aliases = module.all_type_aliases(&db);
    assert_eq!(aliases[1].ty(&db), aliases[2].ty(&db));
    assert_eq!(aliases[3].ty(&db), aliases[4].ty(&db));
}

#[test]
fn duplicate_associated_bindings_are_diagnosed_in_aliases_and_calls() {
    for use_site in [
        "type Bad = Family<trait HasItem<Item = u8, Item = u16>>",
        "fn bad() { accept<trait HasItem<Item = u8, Item = u16>>() }",
    ] {
        let mut db = HirAnalysisTestDb::default();
        let file = db.new_stand_alone(
            "duplicate_family_bindings.fe".into(),
            &format!(
                "trait HasItem {{ type Item }}\nstruct Family<P: * -> Constraint> {{}}\nfn accept<P: * -> Constraint>() {{}}\n{use_site}"
            ),
        );
        let (module, _) = db.top_mod(file);
        let diagnostics = db.run_on_top_mod(module);
        assert!(
            diagnostics.iter().any(|diagnostic| {
                diagnostic.to_complete(&db).message == "`Item` is bound more than once"
            }),
            "{use_site}"
        );
    }
}

#[test]
fn family_capture_uses_the_enclosing_impls_associated_binding() {
    let mut db = HirAnalysisTestDb::default();
    let file = db.new_stand_alone(
        "family_captures_impl_binding.fe".into(),
        r#"
trait Rel<T> {}
struct Family<P: * -> Constraint> {}
trait Parts {
    type Left
    type Right
}
struct Pair {}
impl Parts for Pair {
    type Left = Family<trait Rel<Self::Right>>
    type Right = u256
}
fn verify(value: <Pair as Parts>::Left) -> Family<trait Rel<u256>> {
    value
}
"#,
    );
    let (module, _) = db.top_mod(file);
    db.assert_no_diags(module);
}

#[test]
fn impls_over_families_with_projections_overlap_in_coherence() {
    // `Holder` gives `Assoc` an implementation: without one the bound `T: Assoc`
    // of the impls below cannot hold for any type, and nothing overlaps.
    let header = "trait Assoc {\n    type Item\n}\ntrait Rel<T> {}\ntrait Other<T> {}\ntrait Marker {}\nstruct Family<P: * -> Constraint> {}\nstruct Holder {}\nimpl Assoc for Holder {\n    type Item = u8\n}\n";
    let codes = |body: &str| diagnostic_codes("family_overlap.fe", &format!("{header}{body}"));

    // Two impls whose family arguments are the same projection overlap.
    assert_eq!(
        codes(
            "impl<T: Assoc> Marker for Family<trait Rel<T::Item>> {}\n\
             impl<U: Assoc> Marker for Family<trait Rel<U::Item>> {}\n"
        ),
        ["5-0001"]
    );
    // Different families do not overlap.
    assert_eq!(
        codes(
            "impl<T: Assoc> Marker for Family<trait Rel<T::Item>> {}\n\
             impl<U: Assoc> Marker for Family<trait Other<U::Item>> {}\n"
        ),
        Vec::<String>::new()
    );
}

#[test]
fn omitted_and_written_arguments_name_different_families() {
    let header = "trait Fixed<const N: usize = 4> {}\ntrait Kind<T = u8> {}\ntrait Hash<Rhs = Self> {}\nstruct ForField<P: * -> Constraint, A> {}\n";
    let diagnostics =
        |body: &str| diagnostic_codes("family_defaults.fe", &format!("{header}{body}"));

    // Closed defaults (those not naming `Self`) are completed where a family is
    // written, so omitting them names the same family as writing them out.
    assert_eq!(
        diagnostics(
            "fn c1(_ x: own ForField<trait Fixed, u8>) -> ForField<trait Fixed<4>, u8> { x }\n"
        ),
        Vec::<String>::new()
    );
    assert_eq!(
        diagnostics(
            "fn c2(_ x: own ForField<trait Kind, u8>) -> ForField<trait Kind<u8>, u8> { x }\n"
        ),
        Vec::<String>::new()
    );
    // The same spelling twice, and written constants that evaluate alike, are
    // one family.
    assert_eq!(
        diagnostics(
            "fn c0(_ x: own ForField<trait Fixed<4>, u8>) -> ForField<trait Fixed<{ 2 + 2 }>, u8> { x }\n"
        ),
        Vec::<String>::new()
    );
    // A different written argument is a different family, and a Self-dependent
    // default remains uncompleted until the family is applied.
    assert_eq!(
        diagnostics(
            "fn c3(_ x: own ForField<trait Fixed<5>, u8>) -> ForField<trait Fixed, u8> { x }\n"
        ),
        ["8-0000"]
    );
    assert_eq!(
        diagnostics(
            "fn c4(_ x: own ForField<trait Hash<u8>, u8>) -> ForField<trait Hash, u8> { x }\n"
        ),
        ["8-0000"]
    );

    // Omitting a closed default, writing its value, and writing an equivalent
    // constant expression canonicalize to one family under `ConstCanonMode::Identity`.
    let mut db = HirAnalysisTestDb::default();
    let file = db.new_stand_alone(
        "family_default_identity.fe".into(),
        "trait Fixed<const N: usize = 4> {}\nstruct Family<P: * -> Constraint> {}\ntype A = Family<trait Fixed>\ntype B = Family<trait Fixed<4>>\ntype C = Family<trait Fixed<{ 2 + 2 }>>\n",
    );
    let (module, _) = db.top_mod(file);
    db.assert_no_diags(module);
    let aliases = module.all_type_aliases(&db);
    assert_eq!(
        canonical_alias_ty(&db, aliases[0]),
        canonical_alias_ty(&db, aliases[1])
    );
    assert_eq!(
        canonical_alias_ty(&db, aliases[1]),
        canonical_alias_ty(&db, aliases[2])
    );
}

#[test]
fn a_family_with_an_omitted_default_is_a_concrete_bound() {
    let mut db = HirAnalysisTestDb::default();
    let file = db.new_stand_alone(
        "family_default_bound.fe".into(),
        "trait Fixed<const N: usize = 4> {}\nstruct Family<P: * -> Constraint> {}\ntrait Marker {}\nfn f() where Family<trait Fixed>: Marker {}\n",
    );
    let (module, _) = db.top_mod(file);
    let mut passes = initialize_test_analysis_pass();
    let codes: Vec<_> = passes
        .run_on_module(&db, module)
        .into_iter()
        .map(|diag| diag.to_complete(&db).error_code.to_string())
        .collect();
    assert!(codes.iter().any(|code| code == "6-0005"), "{codes:?}");
}

#[test]
fn family_arguments_satisfy_parameter_bounds() {
    let header = "trait Bar {}\ntrait Foo<T: Bar> {}\nstruct NoBar {}\nstruct HasBar {}\nimpl Bar for HasBar {}\ntrait Sup {}\ntrait Sub<T>: Sup {}\nstruct Family<P: * -> Constraint> {}\n";
    let codes = |body: &str| {
        let mut db = HirAnalysisTestDb::default();
        let file = db.new_stand_alone("family_bounds.fe".into(), &format!("{header}{body}"));
        let (module, _) = db.top_mod(file);
        let mut passes = initialize_test_analysis_pass();
        passes
            .run_on_module(&db, module)
            .into_iter()
            .map(|diag| diag.to_complete(&db).error_code.to_string())
            .collect::<Vec<_>>()
    };

    // The argument of a family must satisfy the trait's bound on that parameter.
    let refused = codes("fn f(_ x: Family<trait Foo<NoBar>>) {}\n");
    assert!(refused.iter().any(|code| code == "6-0003"), "{refused:?}");
    assert_eq!(
        codes("fn f(_ x: Family<trait Foo<HasBar>>) {}\n"),
        Vec::<String>::new()
    );
    // A supertrait is not a requirement of the trait reference; it is checked
    // where the goal is proved.
    assert_eq!(
        codes("fn g(_ x: Family<trait Sub<u8>>) {}\n"),
        Vec::<String>::new()
    );
}

#[test]
fn applied_family_is_checked_as_a_trait_reference() {
    let header = "trait Bar {}\nstruct NoBar {}\nstruct Req<G: (Constraint)> {}\ntype ForField<P: * -> Constraint, A> = Req<P<A>>\nstruct Family<P: * -> Constraint> {}\n";
    let codes = |body: &str| {
        let mut db = HirAnalysisTestDb::default();
        let file = db.new_stand_alone(
            "family_applied_bounds.fe".into(),
            &format!("{header}{body}"),
        );
        let (module, _) = db.top_mod(file);
        let mut passes = initialize_test_analysis_pass();
        passes
            .run_on_module(&db, module)
            .into_iter()
            .map(|diag| diag.to_complete(&db).error_code.to_string())
            .collect::<Vec<_>>()
    };

    for body in [
        "trait Foo<T: Bar> {}\nfn f(_ x: ForField<trait Foo<NoBar>, NoBar>) {}\n",
        "trait Foo<T: Bar = Self> {}\nfn f(_ x: ForField<trait Foo, NoBar>) {}\n",
        "trait Foo<T = Self> where T: Bar {}\nfn f(_ x: ForField<trait Foo, NoBar>) {}\n",
        "trait Pair<X> {}\ntrait Foo<T: Pair<Self>> {}\nstruct NoPair {}\nfn f(_ x: ForField<trait Foo<NoPair>, u8>) {}\n",
        "trait Foo<T: Bar> {}\ntype Same<A> = ForField<trait Foo<A>, A>\nfn f(_ x: Same<NoBar>) {}\n",
        "trait Foo<T: Bar = Self> {}\nfn f<A>(_ x: ForField<trait Foo, A>) {}\n",
        "trait Foo<T: Bar> {}\nfn f(_ x: Family<trait Foo<NoBar>>) {}\n",
        "trait Foo<T: Bar = Self>: Bar {}\nfn f(_ x: ForField<trait Foo, NoBar>) {}\n",
        "trait Foo<T: Bar = Self>: Bar {}\nfn f<A>(_ x: ForField<trait Foo, A>) {}\n",
        "trait HasA { type A }\ntrait Q<T = Self::A>: HasA {}\nfn f<X>(_ x: ForField<trait Q, X>) {}\n",
    ] {
        let found = codes(body);
        assert!(
            found.iter().any(|code| code == "6-0003"),
            "{body}: {found:?}"
        );
    }

    for body in [
        "trait Sup {}\ntrait Sub<T>: Sup {}\nstruct NoSup {}\nfn f(_ x: ForField<trait Sub<u8>, NoSup>) {}\n",
        "trait Foo<T: Bar = Self> {}\nfn f<A: Bar>(_ x: ForField<trait Foo, A>) {}\n",
        "trait Foo<T: Bar = Self>: Bar {}\nfn f<A: Foo>(_ x: ForField<trait Foo, A>) {}\n",
        "trait HasA { type A }\ntrait Q<T = Self::A>: HasA {}\nfn ok(_ x: Family<trait Q>) {}\nfn ok3<X: HasA>(_ x: ForField<trait Q, X>) {}\n",
        "trait HasA { type A }\ntrait Q<T = <Self as HasA>::A>: HasA {}\nfn ok(_ x: Family<trait Q>) {}\n",
    ] {
        assert_eq!(codes(body), Vec::<String>::new(), "{body}");
    }
}

#[test]
fn constraint_kind_bound_needs_no_parentheses() {
    // `Constraint -> *` with and without parentheses is the kind of a type
    // constructor over goals: it accepts one, and refuses a constructor over
    // types.
    for bound in ["Constraint -> *", "(Constraint) -> *"] {
        let accepted =
            format!("struct W<G: (Constraint)> {{}}\nstruct A<F: {bound}> {{}}\ntype Ok = A<W>\n");
        assert_eq!(
            diagnostic_codes("constraint_kind.fe", &accepted),
            Vec::<String>::new(),
            "{accepted}"
        );
        let refused =
            format!("struct Option<T> {{}}\nstruct A<F: {bound}> {{}}\ntype Bad = A<Option>\n");
        assert_eq!(
            diagnostic_codes("constraint_kind.fe", &refused),
            ["3-0001"],
            "{refused}"
        );
    }
}

#[test]
fn recursion_through_a_family_in_an_associated_bound_ends() {
    let mut db = HirAnalysisTestDb::default();
    let file = db.new_stand_alone(
        "family_recursive_projection.fe".into(),
        "trait Rel2<A, B> {}\nstruct Family<P: * -> Constraint> {}\ntrait A<U, X> {\n    type Next: B<U, Family<trait Rel2<Self::Next, Self::Next>>, Y = U>\n    fn m(self)\n}\ntrait B<U, X> {\n    type Y: A<U, X>\n}\nfn f<T: A<U, u8>, U>(_ t: T) {\n    t.m()\n}\n",
    );
    let (module, _) = db.top_mod(file);
    let mut passes = initialize_test_analysis_pass();
    let codes: Vec<_> = passes
        .run_on_module(&db, module)
        .into_iter()
        .map(|diag| diag.to_complete(&db).error_code.to_string())
        .collect();
    assert!(codes.is_empty(), "{codes:?}");
}

#[test]
fn shadowed_family_trait_keeps_its_associated_shape_checks() {
    // Inside `Holder`, the associated type `Driver` shadows the trait `Driver`.
    // A family names the trait as a bound does, so its shape binding without a
    // mode is reported in both places.
    let reports = |body: &str| {
        let mut db = HirAnalysisTestDb::default();
        let file = db.new_stand_alone(
            "shadowed_family_trait.fe".into(),
            &format!(
                "trait Driver {{\n    shape Step\n}}\nstruct Family<P: * -> Constraint> {{}}\n{body}"
            ),
        );
        let (module, _) = db.top_mod(file);
        db.run_on_top_mod(module)
            .iter()
            .map(|diagnostic| diagnostic.to_complete(&db).message)
            .collect::<Vec<_>>()
    };
    let missing_mode = |messages: &[String]| {
        messages
            .iter()
            .filter(|message| *message == "an associated shape needs a mode here")
            .count()
    };
    let plain = reports("fn f(_ x: Family<trait Driver<Step = u256>>) {}\n");
    let shadowed = reports(
        "trait Holder {\n    type Driver: Driver\n    fn f(_ x: Family<trait Driver<Step = u256>>)\n}\n",
    );
    assert_eq!(missing_mode(&plain), 1, "{plain:?}");
    assert_eq!(missing_mode(&shadowed), 1, "{shadowed:?}");
}

#[test]
fn impls_over_an_unresolved_family_application_overlap_with_a_goal() {
    let header = "trait Marker {}\ntrait Foo {}\ntrait Other {}\nstruct Requirement<G: (Constraint)> {}\ntype Apply<P: * -> Constraint, T> = Requirement<P<T>>\n";
    let diagnostics =
        |body: &str| diagnostic_codes("family_application_overlap.fe", &format!("{header}{body}"));

    // The generic impl covers the concrete one with `P = trait Foo`, `T = bool`.
    assert_eq!(
        diagnostics(
            "impl<T, P: * -> Constraint> Marker for Apply<P, T> {}\n\
             impl Marker for Apply<trait Foo, bool> {}\n"
        ),
        ["5-0001"]
    );
    // The same holds with the arguments of the family written out.
    assert_eq!(
        diagnostics(
            "trait Rel<A> {}\n\
             impl<T, P: * -> Constraint> Marker for Apply<P, T> {}\n\
             impl Marker for Apply<trait Rel<u8>, bool> {}\n"
        ),
        ["5-0001"]
    );
    // Either impl alone is accepted.
    assert_eq!(
        diagnostics("impl Marker for Apply<trait Foo, bool> {}\n"),
        Vec::<String>::new()
    );
    assert_eq!(
        diagnostics("impl<T, P: * -> Constraint> Marker for Apply<P, T> {}\n"),
        Vec::<String>::new()
    );
    // Two concrete goals over different traits do not overlap.
    assert_eq!(
        diagnostics(
            "impl Marker for Apply<trait Foo, bool> {}\n\
             impl Marker for Apply<trait Other, bool> {}\n"
        ),
        Vec::<String>::new()
    );
}

/// The error codes of `source`, in the order the analysis reports them.
fn diagnostic_codes(name: &str, source: &str) -> Vec<String> {
    let mut db = HirAnalysisTestDb::default();
    let file = db.new_stand_alone(name.into(), source);
    let (module, _) = db.top_mod(file);
    let mut passes = initialize_test_analysis_pass();
    passes
        .run_on_module(&db, module)
        .into_iter()
        .map(|diag| {
            let complete = diag.to_complete(&db);
            assert!(
                !complete.message.contains("invalid("),
                "{name}: diagnostic message leaked `invalid(`: {}",
                complete.message
            );
            for sub in &complete.sub_diagnostics {
                assert!(
                    !sub.message.contains("invalid("),
                    "{name}: sub-diagnostic leaked `invalid(`: {}",
                    sub.message
                );
            }
            for note in &complete.notes {
                assert!(
                    !note.contains("invalid("),
                    "{name}: note leaked `invalid(`: {note}"
                );
            }
            complete.error_code.to_string()
        })
        .collect()
}

#[test]
fn written_arguments_are_the_identity_of_a_family() {
    // Closed const defaults complete onto the family and normalize when
    // concrete, while generic const expressions still compare by form.
    let mut db = HirAnalysisTestDb::default();
    let file = db.new_stand_alone(
        "family_written_identity.fe".into(),
        "trait Add0<const N: usize, const M: usize = { N + 0 }> {}\nstruct Family<P: * -> Constraint> {}\ntype D = Family<trait Add0<1>>\ntype E = Family<trait Add0<1, 1>>\ntype F = Family<trait Add0<1, { 0 + 1 }>>\n",
    );
    let (module, _) = db.top_mod(file);
    db.assert_no_diags(module);
    let aliases = module.all_type_aliases(&db);
    assert_eq!(
        canonical_alias_ty(&db, aliases[0]),
        canonical_alias_ty(&db, aliases[1])
    );
    assert_eq!(
        canonical_alias_ty(&db, aliases[1]),
        canonical_alias_ty(&db, aliases[2])
    );

    // Across a generic caller, completing `{ K + 1 }` matches writing `{ K + 1 }`,
    // whereas an open Self-dependent default remains uncompleted.
    let shift = "trait Shift<const N: usize, const M: usize = { N + 1 }> {}\ntrait OpenShift<const N: usize, R = Self, const M: usize = { N + 1 }> {}\nstruct Family<P: * -> Constraint> {}\nfn same<const K: usize>(_ x: own Family<trait Shift<K>>) -> Family<trait Shift<K, { K + 1 }>> { x }\n";
    assert_eq!(
        diagnostic_codes("family_written_generic.fe", shift),
        Vec::<String>::new()
    );
    let open_shift = "trait OpenShift<const N: usize, R = Self, const M: usize = { N + 1 }> {}\nstruct Family<P: * -> Constraint> {}\nfn diff<const K: usize>(_ x: own Family<trait OpenShift<K>>) -> Family<trait OpenShift<K, u8, { K + 1 }>> { x }\n";
    assert_eq!(
        diagnostic_codes("family_written_open.fe", open_shift),
        ["8-0000"]
    );
}

#[test]
fn impls_over_spellings_with_and_without_a_default_do_not_overlap() {
    // Closed defaults unify omitted and written spellings so overlapping impls
    // are rejected with 5-0001, while Self-dependent defaults remain distinct.
    let overlapping = [
        "trait Add0<const N: usize, const M: usize = { N + 0 }> {}\nstruct Fam<P: * -> Constraint> {}\ntrait Tag {\n    const fn v() -> u256\n}\nimpl<const K: usize> Tag for Fam<trait Add0<K>> {\n    const fn v() -> u256 { 1 }\n}\nimpl Tag for Fam<trait Add0<1, 1>> {\n    const fn v() -> u256 { 2 }\n}\n",
        "trait Shift<const N: usize, const M: usize = { N + 1 }> {}\nstruct Family<P: * -> Constraint> {}\ntrait Marker {\n    const fn id() -> u256\n}\nimpl<const K: usize> Marker for Family<trait Shift<K>> {\n    const fn id() -> u256 { 1 }\n}\nimpl Marker for Family<trait Shift<4, 5>> {\n    const fn id() -> u256 { 2 }\n}\n",
        "trait HasLen {\n    const LEN: usize\n}\nstruct Four {}\nimpl HasLen for Four {\n    const LEN: usize = 4\n}\ntrait Sized<T: HasLen, const N: usize = { T::LEN }> {}\nstruct Family<P: * -> Constraint> {}\ntrait Marker {\n    const fn id() -> u256\n}\nimpl<T: HasLen> Marker for Family<trait Sized<T>> {\n    const fn id() -> u256 { 1 }\n}\nimpl Marker for Family<trait Sized<Four, 4>> {\n    const fn id() -> u256 { 2 }\n}\n",
        "trait Shift<const N: usize, const M: usize = { N + 1 }> {}\nstruct Family<P: * -> Constraint> {}\ntrait Assoc {\n    type Out\n    fn make() -> Self::Out\n}\nimpl<const K: usize> Assoc for Family<trait Shift<K>> {\n    type Out = u8\n    fn make() -> u8 { 7 }\n}\nimpl Assoc for Family<trait Shift<4, 5>> {\n    type Out = bool\n    fn make() -> bool { true }\n}\n",
    ];
    for source in overlapping {
        let codes = diagnostic_codes("family_spellings_overlap.fe", source);
        assert_eq!(codes, vec!["5-0001".to_string()], "{source}");
    }

    let distinct = "trait Hash<Rhs = Self> {}\nstruct Family<P: * -> Constraint> {}\ntrait Marker {\n    const fn id() -> u256\n}\nimpl Marker for Family<trait Hash> {\n    const fn id() -> u256 { 1 }\n}\nimpl Marker for Family<trait Hash<u8>> {\n    const fn id() -> u256 { 2 }\n}\n";
    assert_eq!(
        diagnostic_codes("family_spellings_open_distinct.fe", distinct),
        Vec::<String>::new()
    );
}

#[test]
fn enclosing_self_argument_is_written_as_it_is() {
    let sources = [
        "struct Family<P: * -> Constraint> {}\ntrait Tr<A, B = A> {\n    fn same(_ x: own Family<trait Tr<Self>>) -> Family<trait Tr<Self, Self>> {\n        x\n    }\n}\n",
        "struct Family<P: * -> Constraint> {}\ntrait Marker {\n    fn id() -> u256\n}\ntrait Tr<A, B = A> {\n    fn check_id() -> u256 {\n        Family<trait Tr<Self>>::id()\n    }\n}\nimpl<T> Marker for Family<trait Tr<T>> {\n    fn id() -> u256 { 42 }\n}\n",
    ];
    let expected = [Vec::<String>::new(), Vec::<String>::new()];
    for (source, expected) in sources.into_iter().zip(expected) {
        assert_eq!(
            diagnostic_codes("family_self_argument.fe", source),
            expected,
            "{source}"
        );
    }
}

#[test]
fn subject_dependent_defaults_are_evaluated_when_applied() {
    // The fault of a default that is filled in from the subject is reported where
    // the family is applied, at the written type that applies it.
    let sources = [
        (
            "3-0073",
            "trait K { const V: usize }\ntrait T<const N: usize = { 1 / Self::V }>: K {}\nstruct Z {}\nimpl K for Z { const V: usize = 0 }\nstruct Req<G: (Constraint)> {}\ntype App<P: * -> Constraint, A> = Req<P<A>>\ntype Bad = App<trait T, Z>\n",
        ),
        (
            "3-0073",
            "trait HasK {\n    const K: usize\n}\ntrait Bad<const N: usize = { Self::K }>: HasK {}\nstruct NoK {}\nstruct Req<G: (Constraint)> {}\ntype ForField<P: * -> Constraint, A> = Req<P<A>>\nfn f(_ x: ForField<trait Bad, NoK>) {}\n",
        ),
        (
            "3-0073",
            "trait HasK {\n    const K: usize\n}\ntrait Bad<T = [u8; 1 / Self::K]>: HasK {}\nstruct ZeroK {}\nimpl HasK for ZeroK {\n    const K: usize = 0\n}\nstruct Req<G: (Constraint)> {}\ntype ForField<P: * -> Constraint, A> = Req<P<A>>\nfn f(_ x: ForField<trait Bad, ZeroK>) {}\n",
        ),
    ];
    for (code, source) in sources {
        let faults = primary_span_texts("family_subject_default_fault.fe", source);
        assert!(
            faults
                .iter()
                .any(|(found, text)| found == code && text.contains("trait ")),
            "{source}: {faults:?}"
        );
    }
    // A generic subject leaves the default unevaluated.
    let generic = "trait K { const V: usize }\ntrait T<const N: usize = { 1 / Self::V }>: K {}\nstruct Req<G: (Constraint)> {}\ntype ForField<P: * -> Constraint, A> = Req<P<A>>\nfn f<X: K>(_ x: ForField<trait T, X>) {}\n";
    assert_eq!(
        diagnostic_codes("family_subject_default_generic.fe", generic),
        Vec::<String>::new()
    );
}

#[test]
fn application_through_a_projection_checks_normalized_goal() {
    // Matches ordinary projection-headed applications (`App<<S as P>::F, N>`
    // with `struct Need<X: B>`): written types that normalize through an
    // associated projection check the normalized goal, while generic field
    // substitution (`Hold<trait Foo>`) is not re-checked at the outer type.
    let failing_sources = [
        (
            "type_alias",
            "trait B {}\ntrait F<R: B = Self> {}\nstruct N {}\ntrait P { type Fam: * -> Constraint }\nstruct S {}\nimpl P for S { type Fam = trait F }\nstruct Req<G: (Constraint)> {}\ntype App<Q: * -> Constraint, A> = Req<Q<A>>\ntype Bad = App<<S as P>::Fam, N>\n",
            vec!["6-0003"],
        ),
        (
            "fn_param",
            "trait Bar {}\ntrait Foo<R: Bar = Self> {}\nstruct NoBar {}\ntrait Provider {\n    type Fam: * -> Constraint\n}\nstruct BadProvider {}\nimpl Provider for BadProvider {\n    type Fam = trait Foo\n}\nstruct Req<G: (Constraint)> {}\ntype App<P: * -> Constraint, A> = Req<P<A>>\nfn bad(_ x: App<<BadProvider as Provider>::Fam, NoBar>) {}\n",
            vec!["6-0003"],
        ),
        (
            "alias_and_field",
            "trait Bar {}\ntrait Foo<R: Bar = Self> {}\nstruct NoBar {}\ntrait Provider {\n    type Fam: * -> Constraint\n}\nstruct BadProvider {}\nimpl Provider for BadProvider {\n    type Fam = trait Foo\n}\nstruct Req<G: (Constraint)> {}\ntype App<P: * -> Constraint, A> = Req<P<A>>\ntype BadAlias = App<<BadProvider as Provider>::Fam, NoBar>\nstruct BadStruct {\n    x: BadAlias\n}\n",
            vec!["6-0003", "6-0003"],
        ),
    ];
    for (name, source, expected) in failing_sources {
        assert_eq!(
            diagnostic_codes(&format!("family_through_projection_{name}.fe"), source),
            expected,
            "{name}: {source}"
        );
    }

    let ok_sources = [
        (
            "satisfied_projection",
            "trait Bar {}\ntrait Foo<R: Bar = Self> {}\nstruct YesBar {}\nimpl Bar for YesBar {}\ntrait Provider { type Fam: * -> Constraint }\nstruct GoodProvider {}\nimpl Provider for GoodProvider { type Fam = trait Foo }\nstruct Req<G: (Constraint)> {}\ntype App<P: * -> Constraint, A> = Req<P<A>>\ntype Good = App<<GoodProvider as Provider>::Fam, YesBar>\n",
        ),
        (
            "field_substitution_not_rechecked",
            "trait Bar {}\ntrait Foo<R: Bar = Self> {}\nstruct NoBar {}\nstruct YesBar {}\nimpl Bar for YesBar {}\nstruct Req<G: (Constraint)> {}\nstruct Hold<P: * -> Constraint> {\n    x: Req<P<NoBar>>,\n}\nfn g(_ x: Hold<trait Foo>) {}\n",
        ),
    ];
    for (name, source) in ok_sources {
        assert_eq!(
            diagnostic_codes(&format!("family_through_projection_{name}.fe"), source),
            Vec::<String>::new(),
            "{name}: {source}"
        );
    }
}

/// The code of each error of `source` and the text of its primary span.
fn primary_span_texts(name: &str, source: &str) -> Vec<(String, String)> {
    let mut db = HirAnalysisTestDb::default();
    let file = db.new_stand_alone(name.into(), source);
    let (module, _) = db.top_mod(file);
    let mut passes = initialize_test_analysis_pass();
    passes
        .run_on_module(&db, module)
        .into_iter()
        .map(|diag| {
            let complete = diag.to_complete(&db);
            let text = complete
                .sub_diagnostics
                .iter()
                .find(|sub| sub.style == common::diagnostics::LabelStyle::Primary)
                .and_then(|sub| sub.span.as_ref())
                .map(|span| {
                    let range = span.range;
                    source[usize::from(range.start())..usize::from(range.end())].to_string()
                })
                .unwrap_or_default();
            (complete.error_code.to_string(), text)
        })
        .collect()
}

#[test]
fn unapplied_constant_requirements_follow_resolved_loop_dependencies() {
    let prelude = r#"
trait Bar {}
struct Arr<const N: usize> {}
struct Fam<P: * -> Constraint> {}
trait Limit { const END: usize }
struct Three {}
impl Limit for Three { const END: usize = 3 }
const STEP: usize = 1
const fn step() -> usize { 7 }
const fn bump<X>() -> usize { 1 }
type Byte<const K: usize> = u8
type Fixed<const K: usize> = Three
trait FixedN<const K: usize> {}
type ByteOf<P: * -> Constraint> = u8
"#;
    let check = |formals: &str, supertraits: &str, computation: &str, use_site: &str| {
        let src = format!(
            "{prelude}\ntrait T<{formals}>{supertraits}\n    where Arr<{{\n{computation}\n    }}>: Bar\n{{}}\n{use_site}\n"
        );
        primary_span_texts("unapplied_deferred_requirements.fe", &src)
    };
    let block = "        let i: usize = N\n        i";
    let loop_ =
        "        var i: usize = 0\n        while i < N {\n            i += 1\n        }\n        i";
    let alias = "type Test = Fam<trait T<3>>";
    let missing = |span: &str| vec![("6-0003".to_string(), span.to_string())];
    for computation in [block, loop_] {
        assert_eq!(
            check("const N: usize", "", computation, alias),
            missing("trait T<3>")
        );
        assert!(
            check(
                "const N: usize",
                "",
                computation,
                &format!("impl Bar for Arr<3> {{}}\n{alias}"),
            )
            .is_empty()
        );
        assert_eq!(
            check(
                "const N: usize",
                "",
                computation,
                "fn test<const M: usize>(_ x: Fam<trait T<M>>) {}",
            ),
            missing("trait T<M>")
        );
    }

    let open = "const N: usize, R = Self, const M: usize = 4";
    for computation in [
        loop_.replace("i < N", "i < M"),
        loop_.replace("\n        i", "\n        if N == 0 { M } else { i }"),
    ] {
        assert!(check(open, "", &computation, alias).is_empty());
    }
    let closed_default = "const N: usize, const M: usize = 4";
    assert_eq!(
        check(closed_default, "", &loop_.replace("i < N", "i < M"), alias,),
        missing("trait T<3>")
    );
    for computation in [
        loop_.replace("i < N", "i < Self::END"),
        loop_.replace(
            "\n        i",
            "\n        if N == 0 { Self::END } else { i }",
        ),
    ] {
        assert!(check("const N: usize", ": Limit", &computation, alias).is_empty());
    }
    let concrete_assoc = loop_.replace("i < N", "i < N + Three::END - 3");
    assert_eq!(
        check("const N: usize", "", &concrete_assoc, alias),
        missing("trait T<3>")
    );
    let shadowed = loop_.replace("i += 1", "let step: usize = 1\n            i += step");
    assert_eq!(check(open, "", &shadowed, alias), missing("trait T<3>"));
    let closed_cases = [
        (
            "const N: usize",
            loop_.replace("i += 1", "let _: [u8; {1}] = [0]\n            i += 1"),
        ),
        (
            "const N: usize, STEP = u8",
            loop_.replace("i += 1", "i += STEP"),
        ),
        (
            "const N: usize",
            loop_.replace("i += 1", "let _: Byte<{1}> = 0\n            i += 1"),
        ),
        (
            "const N: usize, bump = u8",
            loop_.replace("i += 1", "i += bump<u8>()"),
        ),
        (
            "const N: usize",
            loop_.replace("i < N", "i < N + Fixed<{STEP}>::END - 3"),
        ),
        (
            "const N: usize",
            loop_.replace(
                "i += 1",
                "let _: ByteOf<trait FixedN<{STEP}>> = 0\n            i += 1",
            ),
        ),
        (
            "const N: usize",
            loop_.replace("i += 1", "const LOCAL: usize = STEP\n            i += 1"),
        ),
        (
            "const N: usize",
            loop_.replace(
                "i += 1",
                "const LOCAL: usize = STEP\n            i += LOCAL",
            ),
        ),
        (
            "const N: usize",
            loop_.replace("i += 1", "let _: ByteOf<trait FixedN<{N}>> = 0\n            i += 1"),
        ),
        (
            "const N: usize, STEP = u8",
            loop_.replace("i += 1", "let _: Byte<STEP> = 0\n            i += 1"),
        ),
        (
            "const N: usize",
            loop_.replace(
                "while i < N",
                "type ScopeFixed<const K: usize> = Three\n        while i < N + ScopeFixed<{STEP}>::END - 3",
            ),
        ),
        (
            "const N: usize",
            loop_.replace("i += 1", "i += bump<String<{ if true { 1 } else { N } }>>()"),
        ),
    ];
    let mut wrong = Vec::new();
    for (formals, computation) in closed_cases {
        let diagnostics = check(formals, "", &computation, alias);
        if diagnostics != missing("trait T<3>") {
            wrong.push((formals, computation, diagnostics));
        }
    }
    assert!(wrong.is_empty(), "{wrong:#?}");
    for (formals, computation) in [
        (
            "const N: usize, R = Self, bump = u8",
            loop_.replace("i += 1", "i += bump<bump>()"),
        ),
        (open, loop_.replace("i < N", "i < N + Fixed<{M}>::END - 3")),
        (
            open,
            loop_.replace(
                "i += 1",
                "let _: ByteOf<trait FixedN<{M}>> = 0\n            i += 1",
            ),
        ),
        (open, loop_.replace("i += 1", "let _: Byte<M> = 0\n            i += 1")),
        (
            open,
            loop_.replace(
                "while i < N",
                "type ScopeFixed<const K: usize> = Three\n        while i < N + ScopeFixed<{M}>::END - 3",
            ),
        ),
        (
            open,
            loop_.replace("i += 1", "i += bump<String<{ if true { 1 } else { M } }>>()"),
        ),
    ] {
        assert!(check(formals, "", &computation, alias).is_empty());
    }
    let used_open = loop_.replace("i += 1", "const LOCAL: usize = M\n            i += LOCAL");
    assert_eq!(
        check(open, "", &used_open, alias),
        vec![("8-0090".to_string(), "M".to_string())]
    );

    let failed_block = block.replace("= N", "= N - 5");
    let failed_loop = loop_.replace("i < N", "i < N - 5");
    assert_eq!(
        check("const N: usize", "", &failed_loop, alias),
        check("const N: usize", "", &failed_block, alias),
    );
}

#[test]
fn a_family_is_not_completed_where_it_is_written() {
    // A family has no subject, so nothing in it is filled in from a default: a
    // default that fails for the written arguments is a fault of the trait
    // reference the family forms when it is applied, not of the family.
    let header = "trait NoDef<T> {}\ntrait Tr<const A: usize, const D: usize = { A + 1 }, Rhs = Self, const B: usize = { 1 / (A - 1) }> {}\nstruct Fam<P: * -> Constraint> {}\nstruct Req<G: (Constraint)> {}\ntype App<P: * -> Constraint, A> = Req<P<A>>\n";
    let codes =
        |body: &str| diagnostic_codes("family_not_completed.fe", &format!("{header}{body}"));

    assert_eq!(
        codes("type Direct = Fam<trait Tr<1>>\n"),
        Vec::<String>::new()
    );
    assert_eq!(
        codes("type Alias<const K: usize> = Fam<trait Tr<K>>\ntype Sub = Alias<1>\n"),
        Vec::<String>::new()
    );
    assert_eq!(
        codes("type Fine = App<trait Tr<2>, u8>\n"),
        Vec::<String>::new()
    );
    // Applied, the family is the reference `u8: Tr<1>`, which master reports
    // for the same reference written as a bound.
    assert_eq!(codes("type Bad = App<trait Tr<1>, u8>\n"), ["3-0073"]);
    // A trait that needs an argument cannot be applied to any subject, so the
    // missing argument is reported where the family is written.
    assert_eq!(codes("type Open = Fam<trait NoDef>\n"), ["2-0011"]);
    assert_eq!(codes("type Short = App<trait NoDef, u8>\n"), ["2-0011"]);
}

#[test]
fn applied_family_is_its_head_applied_to_arguments_bindings_and_subject() {
    let mut db = HirAnalysisTestDb::default();
    let file = db.new_stand_alone(
        "family_spine.fe".into(),
        r#"
trait Shift<const N: usize> {}
trait HasParts {
    type Left
    type Right
}
struct Req<G: (Constraint)> {}
type ForField<P: * -> Constraint, T> = Req<P<T>>
type Shifted = ForField<trait Shift<4>, u8>
type PartsA = ForField<trait HasParts<Right = u16, Left = u8>, bool>
type PartsB = ForField<trait HasParts<Left = u8, Right = u16>, bool>
"#,
    );
    let (module, _) = db.top_mod(file);
    db.assert_no_diags(module);
    let aliases = module.all_type_aliases(&db);
    let family = |index: usize| aliases[index].ty(&db).generic_args(&db)[0];

    let shifted = family(1);
    let head = shifted.family_head(&db).expect("a family head");
    assert_eq!(
        head.trait_(&db).name(&db).to_opt().unwrap().data(&db),
        "Shift"
    );
    assert_eq!(head.written(&db), 1);
    assert!(head.bindings(&db).is_empty());
    let (base, children) = shifted.decompose_ty_app(&db);
    assert_eq!(*base.data(&db), TyData::TyBase(TyBase::TraitFamily(head)));
    let printed: Vec<_> = children
        .iter()
        .map(|ty| ty.pretty_print(&db).to_string())
        .collect();
    assert_eq!(printed, ["4", "u8"]);

    // The bindings come after the written arguments, in the order of their
    // names, and the subject last, whatever order they were written in.
    let (parts, children) = family(2).decompose_ty_app(&db);
    let printed: Vec<_> = children
        .iter()
        .map(|ty| ty.pretty_print(&db).to_string())
        .collect();
    assert_eq!(printed, ["u8", "u16", "bool"]);
    assert_eq!(family(2), family(3));
    assert_eq!(parts.family_head(&db).unwrap().written(&db), 0);
}

#[test]
fn plain_const_param_traits_form_families_and_refuse_invalid() {
    let prelude = "\
trait K {
    type V
    const C: usize
}
struct One {}
impl K for One {
    type V = u8
    const C: usize = 1
}
enum Mode { A, B }
enum BadEnum { A(u8), B }
enum Empty {}
struct NotConst {}
mod M {
    pub type T = u8
    pub enum SubMode { X, Y }
}
use M::SubMode as ImportedMode
type Alias1 = u8
type Alias2 = Alias1
type ModeAlias = Mode
trait HasLen { const LEN: usize }
impl HasLen for One { const LEN: usize = 4 }
trait Unimplemented {}
fn require<X: Unimplemented>() {}
struct Fam<P: * -> Constraint> {}
struct Req<G: (Constraint)> {}
type App<P: * -> Constraint, S> = Req<P<S>>
";
    let ok = format!(
        "{prelude}\
trait Plain<const N: usize> {{}}
trait PlainBool<const B: bool> {{}}
trait PlainEnum<const E: Mode> {{}}
trait PlainModEnum<const E: M::SubMode> {{}}
trait PlainUseEnum<const E: ImportedMode> {{}}
trait PlainQual<T, const N: M::T> {{}}
trait PlainAlias<const N: Alias2, const E: ModeAlias> {{}}
trait PlainShadowMode<const N: Mode> {{ const Mode: usize }}
trait PlainShadowMod<const N: M::T> {{ const M: usize }}
trait PlainShadowPrim<const N: u8> {{ const u8: usize }}
trait PlainDefault<T: HasLen, const N: usize = {{ T::LEN }}> {{}}
type A = Fam<trait Plain<4>>
type B = Fam<trait PlainBool<true>>
type C = Fam<trait PlainEnum<Mode::A>>
type D = Fam<trait PlainModEnum<M::SubMode::X>>
type E = Fam<trait PlainUseEnum<ImportedMode::Y>>
type F = Fam<trait PlainQual<One, 1>>
type G = Fam<trait PlainAlias<1, Mode::B>>
type H = Fam<trait PlainShadowMode<Mode::A>>
type I = Fam<trait PlainShadowMod<1>>
type J = Fam<trait PlainShadowPrim<1>>
type L = App<trait PlainDefault<One>, u8>
"
    );
    assert_eq!(
        diagnostic_codes("plain_const_ok.fe", &ok),
        Vec::<String>::new(),
        "{ok}"
    );

    // Plain const parameter types still check ranges and argument types.
    let bad_range = format!(
        "{prelude}trait PlainU8<const N: Alias2> {{}}\ntype Bad = Fam<trait PlainU8<300>>\n"
    );
    assert_eq!(
        diagnostic_codes("plain_const_range.fe", &bad_range),
        ["3-0087"]
    );

    let bad_ty = format!(
        "{prelude}trait PlainU8<const N: Alias2> {{}}\ntype Bad = Fam<trait PlainU8<true>>\n"
    );
    assert_eq!(diagnostic_codes("plain_const_ty.fe", &bad_ty), ["3-0011"]);

    // Invalid plain const parameter types never form a family (even with 0 written
    // arguments) and report only their declaration diagnostic, never 6-0003.
    for (name, decl, use_site) in [
        (
            "struct_with_arg",
            "trait Bad<const N: NotConst> {}",
            "type U = Fam<trait Bad<1>>",
        ),
        (
            "struct_zero_arg",
            "trait Bad<const N: NotConst = 1> {}",
            "fn f() { require<Fam<trait Bad>>() }",
        ),
        (
            "string_zero_arg",
            "trait Bad<const N: String = 1> {}",
            "fn f() { require<Fam<trait Bad>>() }",
        ),
        (
            "payload_enum_zero_arg",
            "trait Bad<const N: BadEnum = 1> {}",
            "fn f() { require<Fam<trait Bad>>() }",
        ),
        (
            "empty_enum_zero_arg",
            "trait Bad<const N: Empty = 1> {}",
            "fn f() { require<Fam<trait Bad>>() }",
        ),
    ] {
        let source = format!("{prelude}{decl}\n{use_site}\n");
        let codes = diagnostic_codes(&format!("invalid_plain_{name}.fe"), &source);
        assert!(
            codes.iter().all(|c| c == "3-0009") && !codes.is_empty(),
            "{name}: expected only 3-0009, got {codes:?}\n{source}"
        );
    }
}

#[test]
fn dependent_const_param_refusal_is_order_and_arity_independent() {
    let prelude = "\
trait K { const V: usize }
struct Arr<const X: usize> {}
trait HasA { type A }
impl<const X: usize> HasA for Arr<X> { type A = u8 }
struct One {}
impl K for One { const V: usize = 1 }
struct Fam<P: * -> Constraint> {}
struct Req<G: (Constraint)> {}
type App<P: * -> Constraint, S> = Req<P<S>>
";
    let tr_decl = "trait Tr<T = One, const N: <Arr<T::V> as HasA>::A = 1> where T: K {}\n";
    let sub_decl = "trait Sub: Tr<One, 1> {}\n";
    let uses = [
        "type U = Fam<trait Tr>\n",
        "type U = Fam<trait Tr<One>>\n",
        "type U = Fam<trait Tr<One, 1>>\n",
        "type U = App<trait Tr, u8>\n",
        "type U = App<trait Tr<One>, u8>\n",
        "fn f(_ x: Fam<trait Tr<One, 1>>) {}\n",
        "fn f(_ x: App<trait Tr<One>, u8>) {}\n",
    ];
    for use_site in uses {
        let sub_before = format!("{prelude}{sub_decl}{tr_decl}{use_site}");
        let sub_after = format!("{prelude}{tr_decl}{sub_decl}{use_site}");
        for source in [&sub_before, &sub_after] {
            let faults = primary_span_texts("dep_const_order.fe", source);
            assert_eq!(faults.len(), 1, "{source}: {faults:?}");
            assert_eq!(faults[0].0, "3-0098", "{source}: {faults:?}");
            assert!(faults[0].1.starts_with("trait Tr"), "{source}: {faults:?}");
        }
    }

    // Const expressions mentioning another const param or Self are also refused.
    for extra in [
        "trait DepM<const M: usize, const N: <Arr<{ M + 1 }> as HasA>::A> {}\ntype U = Fam<trait DepM<1, 2>>\n",
        "trait DepS<const N: <Arr<{ Self::V }> as HasA>::A>: K {}\ntype U = Fam<trait DepS<1>>\n",
    ] {
        let source = format!("{prelude}{extra}");
        let codes = diagnostic_codes("dep_const_expr.fe", &source);
        assert_eq!(codes, ["3-0098"], "{source}");
    }
}

#[test]
fn non_plain_const_param_traits_are_refused() {
    let prelude = "\
trait K {
    type V
    const C: usize
}
struct One {}
impl K for One {
    type V = u8
    const C: usize = 1
}
struct Arr<const N: usize> {}
trait HasA { type A }
impl<const N: usize> HasA for Arr<N> { type A = u8 }
impl HasA for One { type A = u8 }
trait Unimplemented {}
fn require<X: Unimplemented>() {}
struct Fam<P: * -> Constraint> {}
";

    // Non-plain const parameter types (projections, aliases to projections,
    // closed trait-const projections, self-references, mutual cycles, generic
    // nominals/aliases with defaults) are uniformly refused with 3-0098 and
    // never silently bypass `Unimplemented` or produce 16-0010.
    for (name, decl) in [
        (
            "closed_proj",
            "trait Bad<const N: <One as K>::V = 1> {}\nfn f() { require<Fam<trait Bad>>() }",
        ),
        (
            "closed_trait_const_proj",
            "trait Bad<const N: <Arr<<One as K>::C> as HasA>::A = 1> {}\nfn f() { require<Fam<trait Bad<1>>>() }",
        ),
        (
            "alias_to_proj",
            "type PA = <One as HasA>::A\ntrait Bad<const N: PA = 1> {}\nfn f() { require<Fam<trait Bad<1>>>() }",
        ),
        (
            "direct_self_ref",
            "trait Bad<const N: <One as Bad<1>>::A = 1> { type A }\nfn f() { require<Fam<trait Bad<1>>>() }",
        ),
        (
            "self_family_ref",
            "trait Bad<const N: <Fam<trait Bad<1>> as HasA>::A = 1> {}\nfn f() { require<Fam<trait Bad<1>>>() }",
        ),
        (
            "mutual_traits",
            "trait Bad<const N: <One as Other<1>>::B = 1> { type A }\ntrait Other<const N: <One as Bad<1>>::A = 1> { type B }\nfn f() { require<Fam<trait Bad<1>>>() }",
        ),
        (
            "generic_alias_default",
            "type Id<T = <One as Bad<1>>::A> = T\ntrait Bad<const N: Id = 1> { type A }\nfn f() { require<Fam<trait Bad<1>>>() }",
        ),
        (
            "generic_enum_default",
            "enum GMode<T = u8> { A, B }\ntrait Bad<const N: GMode = GMode::A> {}\nfn f() { require<Fam<trait Bad>>() }",
        ),
        (
            "generic_struct_default",
            "struct Wrap<T = <One as Bad<1>>::A> {}\ntrait Bad<const N: Wrap = 1> { type A }\nfn f() { require<Fam<trait Bad<1>>>() }",
        ),
    ] {
        let source = format!("{prelude}{decl}\n");
        let codes = diagnostic_codes(&format!("non_plain_{name}.fe"), &source);
        assert!(
            codes.iter().all(|c| c == "3-0098") && !codes.is_empty(),
            "{name}: expected only 3-0098, got {codes:?}\n{source}"
        );
    }

    // A missing member of a primitive reports at the declaration.
    let prim_parent =
        format!("{prelude}trait Bad<const N: u8::Mode> {{}}\ntype U = Fam<trait Bad<1>>\n");
    let codes = diagnostic_codes("prim_parent_seg.fe", &prim_parent);
    assert_eq!(codes, ["2-0002"]);

    // Empty generic arguments on a module segment must not bypass the plain const parameter check.
    let mod_empty_non_plain = format!(
        "{prelude}mod m {{ pub trait Foo<T: super::K<V = u8>, const N: T::V> {{}} }}\nfn f() {{ require<Fam<trait m<>::Foo<One, 1>>>() }}\n"
    );
    let codes = diagnostic_codes("mod_empty_non_plain.fe", &mod_empty_non_plain);
    assert_eq!(codes, ["3-0098"], "{codes:?}");

    // `Trait<args>::Self<args>` must also be refused (`3-0098`).
    let trait_self_non_plain = format!(
        "{prelude}trait Foo<T: K<V = u8>, const N: T::V> {{}}\nfn f() {{ require<Fam<trait Foo<One, 1>::Self<One, 1>>>() }}\n"
    );
    let codes = diagnostic_codes("trait_self_non_plain.fe", &trait_self_non_plain);
    assert_eq!(codes, ["3-0098"], "{codes:?}");
}

#[test]
fn family_const_parameter_diagnostics_follow_the_declaration() {
    let source = r#"
trait HasTy { type Ty }
struct S {}
impl HasTy for S { type Ty = usize }
trait Invalid<const N: String<8>> {}
trait Mixed<T: HasTy<Ty = usize>, const Bad: [u8; 2], const Good: T::Ty, const Flag: bool> {}
struct Fam<P: * -> Constraint> {}
type InvalidUse = Fam<trait Invalid<"a">>
fn use_invalid(_ x: Fam<trait Invalid<"b">>) {}
struct DefaultUse<T = Fam<trait Invalid<"c">>> {}
type MixedUse = Fam<trait Mixed<S, { [1, 2] }, 1, 2>>
"#;
    let mut diagnostics = primary_span_texts("family_const_declaration.fe", source);
    diagnostics.sort();
    assert_eq!(
        diagnostics,
        [
            ("3-0009".to_string(), "String<8>".to_string()),
            ("3-0009".to_string(), "[u8; 2]".to_string()),
            ("3-0011".to_string(), "2".to_string()),
            (
                "3-0098".to_string(),
                "trait Mixed<S, { [1, 2] }, 1, 2>".to_string()
            ),
        ]
    );
}

#[test]
fn refused_const_param_trait_self_path_uses_caller_lowering_context() {
    let prelude = "\
trait HasTy { type Ty }
struct S {}
impl HasTy for S { type Ty = usize }
trait NonPlain<T: HasTy<Ty = usize>, const N: T::Ty> {}
trait Marker {}
struct Fam<P: * -> Constraint> {}
";

    // A failing const expression in the parent segment of `NonPlain<...>::Self<...>`
    // must use the caller's lowering context: eager positions report the const
    // expression error (never silent acceptance and never `16-0010`), matching
    // the exact family-free trait bound control.
    for (expr_name, expr, expected_code) in [
        ("undefined_var", "nope", "8-0012"),
        ("type_mismatch", "1 + true", "2-0013"),
    ] {
        let ctrl_src = format!("{prelude}fn f<X: NonPlain<S, {{ {expr} }}>::Self<S, 1>>() {{}}\n");
        let ctrl_codes = diagnostic_codes(&format!("nonplain_ctrl_{expr_name}.fe"), &ctrl_src);
        assert!(
            ctrl_codes.iter().any(|c| c == expected_code),
            "control {expr_name}: expected {expected_code}, got {ctrl_codes:?}"
        );
        assert!(
            !ctrl_codes.iter().any(|c| c == "16-0010"),
            "control {expr_name}: unexpected 16-0010 in {ctrl_codes:?}"
        );

        let fam = format!("Fam<trait NonPlain<S, {{ {expr} }}>::Self<S, 1>>");
        for (pos, body) in [
            ("param", format!("fn f(_ x: {fam}) {{}}")),
            ("ret", format!("fn f() -> {fam} {{ loop {{}} }}")),
            ("field", format!("struct Hold {{ x: {fam} }}")),
            ("alias", format!("type A = {fam}")),
            (
                "where_subject",
                format!("fn f<T>() where ({fam}, T): Marker {{}}"),
            ),
            ("body", format!("fn f() {{ let _x: {fam} = loop {{}} }}")),
        ] {
            let src = format!("{prelude}{body}\n");
            let codes = diagnostic_codes(&format!("nonplain_{expr_name}_{pos}.fe"), &src);
            assert!(
                codes.iter().any(|c| c == expected_code),
                "{expr_name} @ {pos}: expected {expected_code}, got {codes:?}"
            );
            assert!(
                !codes.iter().any(|c| c == "16-0010"),
                "{expr_name} @ {pos}: unexpected 16-0010 in {codes:?}"
            );
        }

        // Impl headers match the exact family-free impl-header control: `{ nope }`
        // reports `8-0012`, while an unused impl header's const-arg type mismatch
        // matches the family-free control on the main branch.
        let impl_ctrl_src =
            format!("{prelude}impl NonPlain<S, {{ {expr} }}>::Self<S, 1> for S {{}}\n");
        let impl_fam_src = format!("{prelude}impl Marker for {fam} {{}}\n");
        let impl_ctrl_codes = diagnostic_codes(
            &format!("nonplain_{expr_name}_impl_ctrl.fe"),
            &impl_ctrl_src,
        );
        let impl_fam_codes =
            diagnostic_codes(&format!("nonplain_{expr_name}_impl_fam.fe"), &impl_fam_src);
        assert_eq!(
            impl_fam_codes, impl_ctrl_codes,
            "{expr_name} @ impl_header: fam={impl_fam_codes:?} vs ctrl={impl_ctrl_codes:?}"
        );
        if expr_name == "undefined_var" {
            assert!(
                impl_fam_codes.iter().any(|c| c == "8-0012"),
                "undefined_var @ impl_header: expected 8-0012, got {impl_fam_codes:?}"
            );
        }

        // Deferred position (type parameter default): the default lowers
        // deferred, so the non-plain const-parameter guard refuses the family
        // with `3-0098` without evaluating the parent const body prematurely.
        let def_src = format!("{prelude}struct Wrap<T = {fam}> {{}}\n");
        let def_codes = diagnostic_codes(&format!("nonplain_{expr_name}_default.fe"), &def_src);
        assert!(
            def_codes.iter().any(|c| c == "3-0098"),
            "{expr_name} @ default: expected 3-0098, got {def_codes:?}"
        );
        assert!(
            !def_codes.iter().any(|c| c == "16-0010"),
            "{expr_name} @ default: unexpected 16-0010 in {def_codes:?}"
        );
    }
}

#[test]
fn family_wf_cycles_converge_across_all_wf_tiers() {
    let prelude = "\
struct Fam<P: * -> Constraint> {}
struct Req<G: (Constraint)> {}
type App<P: * -> Constraint, A> = Req<P<A>>
struct Box<T> {}
trait Outer<A> {}
impl<A> Outer<A> for u8 {}
trait Need<const N: usize> {}
impl Need<1> for u8 {}
";
    // check_trait_inst_wf cycle (generic bound, where clause, mutual bounds).
    let inst_wf_ok = format!(
        "{prelude}\
const fn count<X: Outer<App<trait Loop, u8>>>() -> usize {{ 1 }}
trait Loop<const N: usize = {{ count<u8>() }}> {{}}
type UseLoop = App<trait Loop, u8>

const fn count_w<X>() -> usize where X: Outer<App<trait LoopW, u8>> {{ 1 }}
trait LoopW<const N: usize = {{ count_w<u8>() }}> {{}}
type UseLoopW = App<trait LoopW, u8>

const fn count_a<X: Outer<App<trait LoopB, u8>>>() -> usize {{ 1 }}
const fn count_b<X: Outer<App<trait LoopA, u8>>>() -> usize {{ 1 }}
trait LoopA<const N: usize = {{ count_a<u8>() }}> {{}}
trait LoopB<const N: usize = {{ count_b<u8>() }}> {{}}
type UseMut = App<trait LoopA, u8>
"
    );
    assert_eq!(
        diagnostic_codes("wf_cycle_inst_ok.fe", &inst_wf_ok),
        Vec::<String>::new()
    );

    // check_ty_wf_structural cycle (unapplied family in count param and body).
    let ty_struct_ok = format!(
        "{prelude}\
const fn count(_ x: Box<Fam<trait Loop<u8>>>) -> usize {{
    let _y: Fam<trait Loop<u8>> = Fam {{}}
    1
}}
trait Loop<T> where T: Need<{{ count(Box {{}}) }}> {{}}
type Trigger = Box<Fam<trait Loop<u8>>>
"
    );
    assert_eq!(
        diagnostic_codes("wf_cycle_ty_structural_ok.fe", &ty_struct_ok),
        Vec::<String>::new()
    );

    // check_trait_inst_wf_structural cycle (goal requirement via helper impl).
    let inst_struct_ok = format!(
        "{prelude}\
trait Help {{}}
impl<X> Help for X where X: Need<{{ count() }}> {{}}
const fn count() -> usize {{
    let _y: App<trait Loop, u8> = Req {{}}
    1
}}
trait Loop<T = u8> where T: Help {{}}
type Trigger = Box<App<trait Loop, u8>>
"
    );
    assert_eq!(
        diagnostic_codes("wf_cycle_inst_structural_ok.fe", &inst_struct_ok),
        Vec::<String>::new()
    );

    // Ill-formed oscillating check_trait_inst_wf cycle settles on error, no panic,
    // regardless of whether a top-level Trigger alias appears before, after, or not at all.
    for (name, src) in [
        (
            "wf_cycle_missing_outer.fe",
            "\
struct Req<G: (Constraint)> {}
type App<P: * -> Constraint, A> = Req<P<A>>
trait Outer<A> {}
const fn count<X: Outer<App<trait Loop, u8>>>() -> usize { 1 }
trait Loop<const N: usize = { count<u8>() }> {}
type Trigger = App<trait Loop, u8>
",
        ),
        (
            "wf_cycle_missing_outer_no_trigger.fe",
            "\
struct Req<G: (Constraint)> {}
type App<P: * -> Constraint, A> = Req<P<A>>
trait Outer<A> {}
const fn count<X: Outer<App<trait Loop, u8>>>() -> usize { 1 }
trait Loop<const N: usize = { count<u8>() }> {}
",
        ),
        (
            "wf_cycle_missing_outer_trigger_first.fe",
            "\
struct Req<G: (Constraint)> {}
type App<P: * -> Constraint, A> = Req<P<A>>
trait Outer<A> {}
type Trigger = App<trait Loop, u8>
const fn count<X: Outer<App<trait Loop, u8>>>() -> usize { 1 }
trait Loop<const N: usize = { count<u8>() }> {}
",
        ),
    ] {
        let codes = diagnostic_codes(name, src);
        assert!(
            codes.iter().all(|c| c == "6-0003") && !codes.is_empty(),
            "{name}: {codes:?}"
        );
    }

    // Valid cycle controls with a satisfied Outer bound must settle cleanly on
    // zero errors across declaration permutations, with or without Trigger, and
    // with or without an additional satisfied trait requirement on Loop.
    for (name, src) in [
        (
            "wf_cycle_satisfied_outer.fe",
            "\
struct Req<G: (Constraint)> {}
type App<P: * -> Constraint, A> = Req<P<A>>
trait Outer<A> {}
impl Outer<App<trait Loop, u8>> for u8 {}
const fn count<X: Outer<App<trait Loop, u8>>>() -> usize { 1 }
trait Loop<const N: usize = { count<u8>() }> {}
type Trigger = App<trait Loop, u8>
",
        ),
        (
            "wf_cycle_satisfied_outer_no_trigger.fe",
            "\
struct Req<G: (Constraint)> {}
type App<P: * -> Constraint, A> = Req<P<A>>
trait Outer<A> {}
impl Outer<App<trait Loop, u8>> for u8 {}
const fn count<X: Outer<App<trait Loop, u8>>>() -> usize { 1 }
trait Loop<const N: usize = { count<u8>() }> {}
",
        ),
        (
            "wf_cycle_satisfied_outer_trigger_first.fe",
            "\
struct Req<G: (Constraint)> {}
type App<P: * -> Constraint, A> = Req<P<A>>
trait Outer<A> {}
type Trigger = App<trait Loop, u8>
const fn count<X: Outer<App<trait Loop, u8>>>() -> usize { 1 }
trait Loop<const N: usize = { count<u8>() }> {}
impl Outer<App<trait Loop, u8>> for u8 {}
",
        ),
        (
            "wf_cycle_satisfied_outer_concrete_need_ok.fe",
            "\
struct Req<G: (Constraint)> {}
type App<P: * -> Constraint, A> = Req<P<A>>
trait Need<const N: usize> {}
impl Need<1> for u8 {}
trait Outer<A> {}
impl Outer<App<trait Loop, u8>> for u8 {}
const fn count<X: Outer<App<trait Loop, u8>>>() -> usize { 1 }
trait Loop<const N: usize = { count<u8>() }, T = Self> where T: Need<N> {}
type Trigger = App<trait Loop, u8>
",
        ),
        (
            "wf_cycle_satisfied_outer_concrete_need_ok_no_trigger.fe",
            "\
struct Req<G: (Constraint)> {}
type App<P: * -> Constraint, A> = Req<P<A>>
trait Need<const N: usize> {}
impl Need<1> for u8 {}
trait Outer<A> {}
impl Outer<App<trait Loop, u8>> for u8 {}
const fn count<X: Outer<App<trait Loop, u8>>>() -> usize { 1 }
trait Loop<const N: usize = { count<u8>() }, T = Self> where T: Need<N> {}
",
        ),
        (
            "wf_cycle_satisfied_outer_explicit_generic_need_ok.fe",
            "\
struct Req<G: (Constraint)> {}
type App<P: * -> Constraint, A> = Req<P<A>>
trait Need<const N: usize> {}
impl Need<1> for u8 {}
trait Outer<A> {}
impl<T: Loop<1> + Need<1>> Outer<App<trait Loop, T>> for T {}
impl Loop<1> for u8 {}
const fn count<X: Outer<App<trait Loop, u8>>>() -> usize { 1 }
trait Loop<const N: usize = { count<u8>() }, T = Self> where T: Need<N> {}
type Trigger = App<trait Loop, u8>
",
        ),
    ] {
        assert_eq!(diagnostic_codes(name, src), Vec::<String>::new(), "{name}");
    }

    // Without T: Need<1>, impl<T: Loop<1>> fails both T: Loop<1> and
    // App<trait Loop, T>, matching the ordinary bound impl<T: Loop<1>>.
    let missing_need_in_generic_impl = "\
struct Req<G: (Constraint)> {}
type App<P: * -> Constraint, A> = Req<P<A>>
trait Need<const N: usize> {}
impl Need<1> for u8 {}
trait Outer<A> {}
impl<T: Loop<1>> Outer<App<trait Loop, T>> for T {}
impl Loop<1> for u8 {}
const fn count<X: Outer<App<trait Loop, u8>>>() -> usize { 1 }
trait Loop<const N: usize = { count<u8>() }, T = Self> where T: Need<N> {}
type Trigger = App<trait Loop, u8>
";
    assert_eq!(
        diagnostic_codes(
            "wf_cycle_generic_impl_missing_need.fe",
            missing_need_in_generic_impl,
        ),
        vec!["6-0003", "6-0003"],
        "generic impl missing Need<1> assumption"
    );

    // With a satisfied Outer bound and an unsatisfied Need requirement on Loop,
    // the cycle settles cleanly on 6-0003 rather than hiding or oscillating.
    let satisfied_outer_bad_need = "\
struct Req<G: (Constraint)> {}
type App<P: * -> Constraint, A> = Req<P<A>>
trait Need<const N: usize> {}
impl Need<2> for u8 {}
trait Outer<A> {}
impl Outer<App<trait Loop, u8>> for u8 {}
const fn count<X: Outer<App<trait Loop, u8>>>() -> usize { 1 }
trait Loop<const N: usize = { count<u8>() }, T = Self> where T: Need<N> {}
type Trigger = App<trait Loop, u8>
";
    let bad_need_codes = diagnostic_codes(
        "wf_cycle_satisfied_outer_bad_need.fe",
        satisfied_outer_bad_need,
    );
    assert!(
        bad_need_codes.iter().all(|c| c == "6-0003") && !bad_need_codes.is_empty(),
        "satisfied_outer_bad_need: {bad_need_codes:?}"
    );

    // Ill-formed check_trait_inst_wf_structural cycle reports 6-0003.
    let unsat_inst_struct = "\
struct Req<G: (Constraint)> {}
type App<P: * -> Constraint, A> = Req<P<A>>
struct Box<T> {}
trait Need<const N: usize> {}
impl Need<2> for u8 {}
trait Help {}
impl<X> Help for X where X: Need<{ count() }> {}
const fn count() -> usize {
    let _y: App<trait Loop, u8> = Req {}
    1
}
trait Loop<T = u8> where T: Help {}
type Trigger = Box<App<trait Loop, u8>>
";
    let codes = diagnostic_codes("wf_cycle_unsat_inst_struct.fe", unsat_inst_struct);
    assert!(
        codes.iter().all(|c| c == "6-0003") && !codes.is_empty(),
        "{codes:?}"
    );
}

#[test]
fn applied_family_requirements_survive_associated_type_lookup() {
    let prelude = "\
trait Bar {}
struct NoBar {}
struct HasBar {}
impl Bar for HasBar {}
trait Foo<T: Bar = Self> {}
struct Req<G: (Constraint)> {}
struct Wrap<T> {}
type App<P: * -> Constraint, A> = Req<P<A>>
type Nested<P: * -> Constraint, A> = Wrap<Req<P<A>>>
trait HasOut { type Out }
impl<G: (Constraint)> HasOut for Req<G> { type Out = u8 }
impl<T> HasOut for Wrap<T> { type Out = u8 }
trait HasMiddle { type Middle }
impl<G: (Constraint)> HasMiddle for Req<G> { type Middle = Req<G> }
trait Provider { type Fam: * -> Constraint }
struct Source {}
impl Provider for Source { type Fam = trait Foo }
trait Make { type Value }
struct Src<P: * -> Constraint> {}
impl<P: * -> Constraint> Make for Src<P> { type Value = Req<P<NoBar>> }
type Hidden<P: * -> Constraint> = Wrap<<Src<P> as Make>::Value>
";
    for (name, ty, span) in [
        (
            "erased",
            "App<trait Foo, NoBar>::Out",
            "App<trait Foo, NoBar>::Out",
        ),
        ("direct", "App<trait Foo, NoBar>", "App<trait Foo, NoBar>"),
        (
            "retained",
            "App<trait Foo, NoBar>::Middle",
            "App<trait Foo, NoBar>::Middle",
        ),
        (
            "segments",
            "App<trait Foo, NoBar>::Middle::Out",
            "App<trait Foo, NoBar>::Middle::Out",
        ),
        (
            "nested",
            "Nested<trait Foo, NoBar>::Out",
            "Nested<trait Foo, NoBar>::Out",
        ),
        (
            "wrapped",
            "Wrap<App<trait Foo, NoBar>::Out>",
            "App<trait Foo, NoBar>::Out",
        ),
        (
            "explicit_bad",
            "App<trait Foo<NoBar>, NoBar>::Out",
            "trait Foo<NoBar>",
        ),
        (
            "projected_producer",
            "App<<Source as Provider>::Fam, NoBar>::Out",
            "App<<Source as Provider>::Fam, NoBar>::Out",
        ),
        (
            "projected_whole",
            "Hidden<trait Foo>::Out",
            "Hidden<trait Foo>::Out",
        ),
        (
            "projected_whole_direct",
            "Hidden<trait Foo>",
            "Hidden<trait Foo>",
        ),
    ] {
        let source = format!("{prelude}type Result = {ty}\n");
        assert_eq!(
            primary_span_texts(&format!("family_receiver_{name}.fe"), &source),
            vec![("6-0003".into(), span.into())],
            "{name}"
        );
    }
    for ty in [
        "App<trait Foo, HasBar>::Out",
        "App<trait Foo<HasBar>, NoBar>::Out",
        "Nested<trait Foo, HasBar>::Out",
        "App<trait Foo, HasBar>::Middle::Out",
        "App<<Source as Provider>::Fam, HasBar>::Out",
        "Hidden<trait Foo<HasBar>>::Out",
    ] {
        let source = format!("{prelude}type Result = {ty}\nconst RESULT: Result = 7\n");
        assert!(
            diagnostic_codes("family_receiver_valid.fe", &source).is_empty(),
            "{ty}"
        );
    }
}

#[test]
fn applied_family_receivers_are_checked_after_value_and_pattern_inference() {
    let prelude = "\
trait Bar {}
struct NoBar {}
struct HasBar {}
impl Bar for HasBar {}
trait Foo<T: Bar = Self> {}
struct Req<G: (Constraint)> {}
type App<P: * -> Constraint, A> = Req<P<A>>
trait HasOut { type Out }
impl<G: (Constraint)> HasOut for Req<G> { type Out = u8 }
trait Value { const V: u8 }
impl Value for u8 { const V: u8 = 7 }
enum Choice<A> { Item(A) }
struct Ticket<G: (Constraint), A> {}
type Branch<P: * -> Constraint, A> = Ticket<P<A>, A>
impl<G: (Constraint), A> HasOut for Ticket<G, A> { type Out = Choice<A> }
impl<G: (Constraint), A> Ticket<G, A> { fn make(_ x: A) -> Self { Ticket {} } }
";
    for (declaration, span) in [
        (
            "fn bad() -> u8 { App<trait Foo, NoBar>::Out::V }",
            "App<trait Foo, NoBar>::Out::V",
        ),
        (
            "fn bad() -> u8 {\n    let _xs: [u8; { (1 + 1) + (1 + 1) }] = [0, 0, 0, 0]\n    App<trait Foo, NoBar>::Out::V\n}",
            "App<trait Foo, NoBar>::Out::V",
        ),
        (
            "fn bad() -> Choice<NoBar> { Branch<trait Foo, NoBar>::Out::Item(NoBar {}) }",
            "Branch<trait Foo, NoBar>::Out::Item",
        ),
        (
            "fn bad() -> Choice<NoBar> { Branch<trait Foo>::Out::Item(NoBar {}) }",
            "Branch<trait Foo>::Out::Item",
        ),
        (
            "fn bad(_ x: Choice<NoBar>) -> u8 { match x { Branch<trait Foo, NoBar>::Out::Item(_) => 1 } }",
            "Branch<trait Foo, NoBar>::Out::Item(_)",
        ),
        (
            "fn bad(_ x: Choice<NoBar>) -> u8 { match x { Branch<trait Foo>::Out::Item(_) => 1 } }",
            "Branch<trait Foo>::Out::Item(_)",
        ),
        (
            "fn bad() { let _x = Branch<trait Foo, NoBar>::make(NoBar {}) }",
            "Branch<trait Foo, NoBar>::make",
        ),
    ] {
        let source = format!("{prelude}{declaration}\n");
        assert_eq!(
            primary_span_texts("family_receiver_value.fe", &source),
            vec![("6-0003".into(), span.into())],
            "{declaration}"
        );
    }
    for declaration in [
        "fn good() -> u8 { App<trait Foo, HasBar>::Out::V }",
        "fn good() -> Choice<HasBar> { Branch<trait Foo>::Out::Item(HasBar {}) }",
        "fn good(_ x: Choice<HasBar>) -> u8 { match x { Branch<trait Foo>::Out::Item(_) => 1 } }",
        "fn good() { let _x = Branch<trait Foo>::make(HasBar {}) }",
    ] {
        let source = format!("{prelude}{declaration}\n");
        assert!(
            diagnostic_codes("family_receiver_value_valid.fe", &source).is_empty(),
            "{declaration}"
        );
    }
}

#[test]
fn applied_family_receivers_keep_an_inferred_head() {
    let prelude = "\
trait Bar {}
struct NoBar {}
struct HasBar {}
impl Bar for HasBar {}
trait Foo<T: Bar = Self> {}
struct Fam<P: * -> Constraint> {}
enum Choice<A> { Item(A) }
struct Ticket<G: (Constraint), A> {}
type Branch<P: * -> Constraint> = Ticket<P<NoBar>, Fam<P>>
mod paths {
    pub type Branch<P: * -> Constraint> = super::Ticket<P<super::NoBar>, super::Fam<P>>
}
trait Select { type Out }
impl<G: (Constraint), A> Select for Ticket<G, A> { type Out = Choice<A> }
impl<G: (Constraint), A> Ticket<G, A> { fn consume(_ x: A) -> u8 { 7 } }
";
    let cases = [
        (
            "fn bad(_ x: Fam<trait Foo>) -> u8 { Branch<trait Foo>::consume(x) }",
            false,
        ),
        (
            "fn bad(_ x: Fam<trait Foo>) -> u8 { Branch::consume(x) }",
            false,
        ),
        (
            "fn bad(_ x: Fam<trait Foo>) -> u8 { paths::Branch::consume(x) }",
            false,
        ),
        (
            "fn bad(_ x: Choice<Fam<trait Foo>>) -> u8 { match x { Branch::Out::Item(_) => 1 } }",
            false,
        ),
        ("type Bad = Branch<trait Foo>", false),
        (
            "fn good(_ x: Fam<trait Foo<HasBar>>) -> u8 { Branch::consume(x) }",
            true,
        ),
        (
            "fn good(_ x: Fam<trait Foo<HasBar>>) -> u8 { paths::Branch::consume(x) }",
            true,
        ),
        (
            "fn good(_ x: Choice<Fam<trait Foo<HasBar>>>) -> u8 { match x { Branch::Out::Item(_) => 1 } }",
            true,
        ),
    ];
    let unexpected: Vec<_> = cases
        .into_iter()
        .filter_map(|(declaration, lawful)| {
            let source = format!("{prelude}{declaration}\n");
            let actual = primary_span_texts("family_receiver_head.fe", &source);
            let expected = if lawful { vec![] } else { vec!["6-0003"] };
            (actual
                .iter()
                .map(|(code, _)| code.as_str())
                .collect::<Vec<_>>()
                != expected)
                .then_some((declaration, actual))
        })
        .collect();
    assert!(unexpected.is_empty(), "{unexpected:#?}");
}

#[test]
fn applied_families_in_trait_defaults_use_the_completing_assumptions() {
    let prelude = "\
trait Bar {}
struct NoBar {}
struct HasBar {}
impl Bar for HasBar {}
trait Foo<T: Bar = Self> {}
trait Provider { type Fam: * -> Constraint }
struct BadProvider {}
impl Provider for BadProvider { type Fam = trait Foo }
struct GoodProvider {}
impl Provider for GoodProvider { type Fam = trait Foo<HasBar> }
struct Req<G: (Constraint)> {}
type App<P: * -> Constraint, A> = Req<P<A>>
trait Mid<T: Provider, A = App<<T as Provider>::Fam, NoBar>> {}
";
    let cases = [
        (
            "fn bad<T: Provider<Fam = trait Foo>, U: Mid<T>>() {}",
            false,
        ),
        (
            "fn bad<T: Provider<Fam = trait Foo>, U>() where U: Mid<T> {}",
            false,
        ),
        (
            "fn bad<T: Provider<Fam = trait Foo>, U: Mid<T, App<<T as Provider>::Fam, NoBar>>>() {}",
            false,
        ),
        ("fn bad<U: Mid<BadProvider>>() {}", false),
        (
            "fn good<T: Provider<Fam = trait Foo<HasBar>>, U: Mid<T>>() {}",
            true,
        ),
        ("fn good<U: Mid<GoodProvider>>() {}", true),
        ("fn good<T: Provider, U: Mid<T>>() {}", true),
    ];
    let unexpected: Vec<_> = cases
        .into_iter()
        .filter_map(|(declaration, lawful)| {
            let source = format!("{prelude}{declaration}\n");
            let actual = primary_span_texts("family_default_assumptions.fe", &source);
            let expected = if lawful { vec![] } else { vec!["6-0003"] };
            (actual
                .iter()
                .map(|(code, _)| code.as_str())
                .collect::<Vec<_>>()
                != expected)
                .then_some((declaration, actual))
        })
        .collect();
    assert!(unexpected.is_empty(), "{unexpected:#?}");
}

#[test]
fn refused_family_in_type_default_checks_independent_const_slots() {
    let prelude = "\
struct Fam<P: * -> Constraint> {}
struct Wrap<T> {}
struct S {}
trait HasTy { type Ty }
impl HasTy for S { type Ty = usize }
trait Known<const N: <S as HasTy>::Ty> {}
trait Plain<const N: usize> {}
trait Outer<T, const N: <S as HasTy>::Ty> {}
";
    let cases: &[(&str, &[(&str, &str)])] = &[
        (
            "struct D<T = Fam<trait Known<{ 1 / 0 }>>> {}",
            &[("3-0025", "1 / 0"), ("3-0098", "trait Known<{ 1 / 0 }>")],
        ),
        (
            "struct D<T = Wrap<Fam<trait Known<{ 1 / 0 }>>>> {}",
            &[("3-0025", "1 / 0"), ("3-0098", "trait Known<{ 1 / 0 }>")],
        ),
        (
            "type D = Fam<trait Known<{ 1 / 0 }>>",
            &[("3-0025", "1 / 0"), ("3-0098", "trait Known<{ 1 / 0 }>")],
        ),
        (
            "struct D<T = Fam<trait Known<{ 1 }>>> {}",
            &[("3-0098", "trait Known<{ 1 }>")],
        ),
        (
            "struct D<T = Fam<trait Plain<{ 1 / 0 }>>> {}",
            &[("3-0025", "1 / 0")],
        ),
        (
            "struct D<T = Fam<trait Outer<Fam<trait Plain<{ 1 / 0 }>>, 1>>> {}",
            &[
                ("3-0025", "1 / 0"),
                ("3-0098", "trait Outer<Fam<trait Plain<{ 1 / 0 }>>, 1>"),
            ],
        ),
        (
            "type D = Fam<trait Outer<Fam<trait Plain<{ 1 / 0 }>>, 1>>",
            &[
                ("3-0025", "1 / 0"),
                ("3-0098", "trait Outer<Fam<trait Plain<{ 1 / 0 }>>, 1>"),
            ],
        ),
    ];
    for (declaration, expected) in cases {
        let source = format!("{prelude}{declaration}\n");
        let mut actual = primary_span_texts("refused_family_default.fe", &source);
        actual.sort();
        assert_eq!(
            actual,
            expected
                .iter()
                .map(|&(code, site)| (code.into(), site.into()))
                .collect::<Vec<_>>(),
            "{declaration}",
        );
    }
}

#[test]
fn family_defaults_defer_const_bodies_across_all_arg_forms() {
    let cases = [
        (
            "shape_binding_bare",
            "\
trait HasShape { shape Step }
struct Fam<P: * -> Constraint> {}
const fn f() -> usize {
    let _x: S = S {}
    2
}
struct S<T = Fam<trait HasShape<Step<ref> = [u8; { f() }]>>> {}
",
        ),
        (
            "shape_binding_moded",
            "\
trait HasShape { shape Step }
struct Fam<P: * -> Constraint> {}
const fn f() -> usize {
    let _x: S = S {}
    2
}
struct S<T = Fam<trait HasShape<Step<ref> = own [u8; { f() }]>>> {}
",
        ),
        (
            "shape_arg",
            "\
trait TakeShape<shape A> {}
struct Fam<P: * -> Constraint> {}
const fn f() -> usize {
    let _x: S = S {}
    2
}
struct S<T = Fam<trait TakeShape<(own [u8; { f() }], u8)>>> {}
",
        ),
        (
            "type_arg_const_generic",
            "\
struct Arr<const N: usize> {}
trait Rel<X> {}
struct Fam<P: * -> Constraint> {}
const fn f() -> usize {
    let _x: S = S {}
    2
}
struct S<T = Fam<trait Rel<Arr<{ f() }>>>> {}
",
        ),
        (
            "assoc_binding_const_generic",
            "\
struct Arr<const N: usize> {}
trait Rel { type Item }
struct Fam<P: * -> Constraint> {}
const fn f() -> usize {
    let _x: S = S {}
    2
}
struct S<T = Fam<trait Rel<Item = Arr<{ f() }>>>> {}
",
        ),
        (
            "assoc_binding_array",
            "\
trait Rel { type Item }
struct Fam<P: * -> Constraint> {}
const fn f() -> usize {
    let _x: S = S {}
    2
}
struct S<T = Fam<trait Rel<Item = [u8; { f() }]>>> {}
",
        ),
    ];
    for (name, source) in cases {
        assert_eq!(
            diagnostic_codes(&format!("fam_defer_{name}.fe"), source),
            Vec::<String>::new(),
            "{name}:\n{source}"
        );
    }
}

#[test]
fn nonfinal_segment_empty_and_nonempty_args_never_bypass_bounds_or_faults() {
    let prelude = "\
mod m {
    pub trait Tr {}
    pub trait HasShape { shape Step }
    pub trait HasItem { type Item }
}
mod outer {
    mod hidden {
        pub trait Tr {}
    }
}
pub trait RootTr {}
struct S {}
type A = S
trait Base {}
trait Unimplemented {}
struct Fam<P: * -> Constraint> {}
fn require<X: Unimplemented>() {}
";

    // Empty generic arguments on non-final module/self/super/ingot/library-root
    // segments match ordinary trait bounds and never silently form an invalid
    // family that satisfies `Unimplemented` or bypasses family checks.
    for (name, item, expected_codes) in [
        (
            "empty_mod_no_hijack",
            "fn f() { require<Fam<trait m<>::Tr>>() }",
            vec!["6-0003"],
        ),
        (
            "empty_self_no_hijack",
            "fn f() { require<Fam<trait self<>::RootTr>>() }",
            vec!["6-0003"],
        ),
        (
            "empty_super_no_hijack",
            "mod sub { fn f() { super::require<super::Fam<trait super<>::RootTr>>() } }",
            vec!["6-0003"],
        ),
        (
            "empty_ingot_no_hijack",
            "fn f() { require<Fam<trait ingot<>::RootTr>>() }",
            vec!["6-0003"],
        ),
        (
            "empty_core_no_hijack",
            "fn f() { require<Fam<trait core<>::functional::Fn<(u8,), Out = u8>>>() }",
            vec!["6-0003"],
        ),
        (
            "empty_mod_shape_fault",
            "type T = Fam<trait m<>::HasShape<Step<ref> = mut u8>>",
            vec!["6-0039"],
        ),
        (
            "empty_mod_binding_fault",
            "type T = Fam<trait m<>::HasItem<NoSuch = u8, Item = u8, Item = u16>>",
            vec!["3-0086", "3-0097"],
        ),
    ] {
        let source = format!("{prelude}{item}\n");
        let mut codes = diagnostic_codes(&format!("nonfinal_{name}.fe"), &source);
        codes.sort();
        assert_eq!(codes, expected_codes, "{name}:\n{source}");
    }

    // Visibility with empty args on a private module segment blames `hidden`,
    // not `Tr`, matching an ordinary trait bound.
    let priv_fam = primary_span_texts(
        "nonfinal_priv_fam.fe",
        &format!("{prelude}fn f(_ x: Fam<trait outer::hidden<>::Tr>) {{}}\n"),
    );
    let priv_bnd = primary_span_texts(
        "nonfinal_priv_bnd.fe",
        &format!("{prelude}fn f<T: outer::hidden<>::Tr>() {{}}\n"),
    );
    assert_eq!(priv_fam, vec![("2-0003".to_string(), "hidden".to_string())]);
    assert_eq!(priv_fam, priv_bnd);

    // Non-empty generic arguments on non-final module segments report 2-0011 at
    // that segment; non-module non-final segments match ordinary bounds.
    for (name, item, expected_code, expected_span) in [
        (
            "nonempty_mod_arg",
            "type T = Fam<trait m<u8>::Tr>",
            "2-0011",
            "m",
        ),
        (
            "nonempty_self_arg",
            "type T = Fam<trait self<u8>::RootTr>",
            "2-0011",
            "self",
        ),
        (
            "nonempty_super_arg",
            "mod sub { type T = super::Fam<trait super<u8>::RootTr> }",
            "2-0011",
            "super",
        ),
        (
            "nonempty_ingot_arg",
            "type T = Fam<trait ingot<u8>::RootTr>",
            "2-0011",
            "ingot",
        ),
        (
            "nonempty_core_arg",
            "type T = Fam<trait core<u8>::functional::Fn<(u8,), Out = u8>>",
            "2-0011",
            "core",
        ),
        (
            "empty_type_segment",
            "type T = Fam<trait S<>::Tr>",
            "2-0002",
            "Tr",
        ),
        (
            "empty_alias_segment",
            "type T = Fam<trait A<>::Tr>",
            "2-0002",
            "Tr",
        ),
        (
            "empty_trait_segment",
            "type T = Fam<trait Base<>::Tr>",
            "2-0002",
            "Tr",
        ),
    ] {
        let source = format!("{prelude}{item}\n");
        let spans = primary_span_texts(&format!("nonfinal_{name}.fe"), &source);
        assert!(
            spans
                .iter()
                .any(|(code, text)| code == expected_code && text == expected_span),
            "{name}: expected ({expected_code}, {expected_span:?}), got {spans:?}"
        );
    }
}

#[test]
fn reexport_visibility_matches_ordinary_trait_bounds() {
    let prelude = "\
mod a {
    mod priv_m {
        pub trait Tr {}
    }
    pub use priv_m as pub_m
    trait PrivTr {}
    pub use PrivTr as PubTr
}
mod ok {
    pub mod pub_m {
        pub trait Tr {}
    }
    pub use pub_m as re_m
    pub trait PubTr {}
    pub use PubTr as ReTr
}
struct Fam<P: * -> Constraint> {}
";

    for (name, family_fn, bound_fn, expected_span) in [
        (
            "reexported_private_mod",
            "fn f(_ x: Fam<trait a::pub_m::Tr>) {}",
            "fn f<T: a::pub_m::Tr>() {}",
            "pub_m",
        ),
        (
            "reexported_private_trait",
            "fn f(_ x: Fam<trait a::PubTr>) {}",
            "fn f<T: a::PubTr>() {}",
            "PubTr",
        ),
        (
            "local_use_of_reexported_private_trait",
            "mod b { use super::a::PubTr\n fn f(_ x: super::Fam<trait PubTr>) {} }",
            "mod b { use super::a::PubTr\n fn f<T: PubTr>() {} }",
            "PubTr",
        ),
    ] {
        let fam_spans = primary_span_texts(
            &format!("vis_fam_{name}.fe"),
            &format!("{prelude}{family_fn}\n"),
        );
        let bnd_spans = primary_span_texts(
            &format!("vis_bnd_{name}.fe"),
            &format!("{prelude}{bound_fn}\n"),
        );
        assert_eq!(
            fam_spans,
            vec![("2-0003".to_string(), expected_span.to_string())],
            "{name}: family={fam_spans:?}, bound={bnd_spans:?}"
        );
        assert_eq!(
            fam_spans, bnd_spans,
            "{name}: family={fam_spans:?}, bound={bnd_spans:?}"
        );
    }

    let ok_src =
        format!("{prelude}fn f(_ x: Fam<trait ok::re_m::Tr>, _ y: Fam<trait ok::ReTr>) {{}}\n");
    assert_eq!(
        diagnostic_codes("vis_reexport_ok.fe", &ok_src),
        Vec::<String>::new()
    );
}

#[test]
fn const_slot_trait_families_follow_typed_const_arrow_kinds() {
    let prelude = "
struct S {}
struct Buf<T, const N: usize> { data: [T; N] }
struct FixedS<const N: usize, T> { x: T }
struct Fam<P: * -> Constraint> {}
struct Req<G: (Constraint)> {}
struct Hold1<P: * -> Constraint> {}
type App<P: * -> Constraint, A> = Req<P<A>>
type AppHkt<P: (* -> *) -> Constraint, F: * -> *> = Req<P<F>>
trait Fixed<const N: usize> {}
trait Rel<T> {}
trait Fun where Self: * -> * {}
trait Fft { type Out: * -> * }
trait Plain { type Out }
";

    // Matching const-slot families and const-filled partial HKT subjects pass.
    let ok_src = format!(
        "{prelude}
type OkFixed = Fam<trait Fixed<4>>
type OkHkt = AppHkt<trait Fun, FixedS<4>>
type OkAssoc = Fam<trait Fft<Out = FixedS<4>>>
"
    );
    assert_eq!(
        diagnostic_codes("const_slot_ok.fe", &ok_src),
        Vec::<String>::new()
    );

    // Const-slot families do not unify with `* -> * -> Constraint` parameters.
    let open_slot_src = format!(
        "{prelude}
fn take<P: * -> * -> Constraint, A, T>(_ r: Req<P<A, T>>) {{}}
fn call_take(r: App<trait Fixed<4>, u8>) {{ take(r) }}
fn hide<P: * -> * -> Constraint, A>(_ x: Fam<P<A>>) -> Hold1<P<u8>> {{ Hold1 {{}} }}
fn call_hide(x: Fam<trait Fixed<4>>) {{ let _h = hide(x) }}
"
    );
    let codes = diagnostic_codes("const_slot_open.fe", &open_slot_src);
    assert_eq!(codes, vec!["8-0000", "8-0031", "8-0000", "8-0031"]);
    assert!(
        !codes.iter().any(|code| code.starts_with("16-")),
        "{codes:?}"
    );

    // Type/const mismatches, HKT subjects, assoc bindings, const items, inherent impls.
    for (name, body, expected) in [
        ("type_for_const", "type A = Fam<trait Fixed<u8>>", "3-0012"),
        (
            "bool_for_usize",
            "type A = Fam<trait Fixed<true>>",
            "3-0011",
        ),
        ("const_for_type", "type A = Fam<trait Rel<4>>", "3-0013"),
        ("missing_const", "type A = Fam<trait Fixed>", "2-0011"),
        ("surplus_const", "type A = Fam<trait Fixed<4, 5>>", "2-0011"),
        ("hkt_string", "type A = AppHkt<trait Fun, String>", "3-0001"),
        ("hkt_buf", "type A = AppHkt<trait Fun, Buf<u8>>", "3-0001"),
        (
            "assoc_string",
            "type A = Fam<trait Fft<Out = String>>",
            "3-0001",
        ),
        (
            "assoc_const_val",
            "fn f<const N: usize>(_ x: Fam<trait Plain<Out = N>>) {}",
            "3-0001",
        ),
        (
            "const_item_family",
            "const C: trait Fixed<4> = { loop {} }",
            "3-0000",
        ),
        ("inherent_impl_family", "impl trait Fixed<4> {}", "6-0011"),
    ] {
        let codes = diagnostic_codes(
            &format!("const_slot_{name}.fe"),
            &format!("{prelude}{body}\n"),
        );
        assert_eq!(codes, vec![expected], "{name}: got {codes:?}");
    }
}

#[test]
fn faulty_trait_path_argument_diagnostics_agree_for_bounds_and_families() {
    let prelude = r#"
mod m {
    pub trait HasHkt {
        type Out: * -> *
        shape Step
    }
}
enum Opt<T> { None, Some(T) }
struct Fam<P: * -> Constraint> {}
trait Derive<P: * -> Constraint> {}
"#;

    // Non-family and family twins with generic args on a module segment:
    // valid bindings emit only 2-0011 (no false 3-0001 / 3-0083); true arg errors agree.
    for (name, body, expected) in [
        (
            "ord_mod_arg_valid_bindings",
            "fn f<T: m<u8>::HasHkt<Out = Opt, Step<ref> = ref u8>>() {}",
            vec!["2-0011"],
        ),
        (
            "fam_mod_arg_valid_bindings",
            "fn f<T: Derive<trait m<u8>::HasHkt<Out = Opt, Step<ref> = ref u8>>>() {}",
            vec!["2-0011"],
        ),
        (
            "ord_mod_arg_bad_kind",
            "fn f<T: m<u8>::HasHkt<Out = u8>>() {}",
            vec!["2-0011", "3-0001"],
        ),
        (
            "fam_mod_arg_bad_kind",
            "fn f<T: Derive<trait m<u8>::HasHkt<Out = u8>>>() {}",
            vec!["2-0011", "3-0001"],
        ),
        (
            "ord_mod_arg_bad_shape",
            "fn f<T: m<u8>::HasHkt<Step = u8>>() {}",
            vec!["2-0011", "3-0084"],
        ),
        (
            "fam_mod_arg_bad_shape",
            "fn f<T: Derive<trait m<u8>::HasHkt<Step = u8>>>() {}",
            vec!["2-0011", "3-0084"],
        ),
        (
            "ord_self_valid_bindings",
            "trait SelfTest {\n    type Out: * -> *\n    shape Step\n    fn f<T: Self<Out = Opt, Step<ref> = ref u8>>() {}\n}",
            vec!["2-0007"],
        ),
        (
            "fam_self_valid_bindings",
            "trait SelfTest {\n    type Out: * -> *\n    shape Step\n    fn f<T: Derive<trait Self<Out = Opt, Step<ref> = ref u8>>>() {}\n}",
            vec!["2-0007"],
        ),
        (
            "ord_self_bad_kind",
            "trait SelfTest {\n    type Out: * -> *\n    shape Step\n    fn f<T: Self<Out = u8>>() {}\n}",
            vec!["2-0007", "3-0001"],
        ),
        (
            "fam_self_bad_kind",
            "trait SelfTest {\n    type Out: * -> *\n    shape Step\n    fn f<T: Derive<trait Self<Out = u8>>>() {}\n}",
            vec!["2-0007", "3-0001"],
        ),
        (
            "fam_prim_parent_no_false_args",
            "type A = Fam<trait u8::HasHkt<Out = Opt, Step<ref> = ref u8>>",
            vec!["2-0002"],
        ),
    ] {
        let mut codes = diagnostic_codes(
            &format!("faulty_path_{name}.fe"),
            &format!("{prelude}{body}\n"),
        );
        codes.sort();
        assert_eq!(codes, expected, "{name}: got {codes:?}");
    }

    // Preserved base `traits_in_scope` supertrait disambiguation without families.
    let disambig_src = r#"
mod c { pub struct S {} }
mod a {
    pub trait Super { fn magic(self) -> u8 { 1 } }
    impl Super for super::c::S {}
}
mod other {
    pub trait Other { fn magic(self) -> u8 { 2 } }
    impl Other for super::c::S {}
}
mod b {
    pub trait Sub: super::a<u8>::Super {}
    pub fn f(s: super::c::S) -> u8 { s.magic() }
}
"#;
    assert_eq!(
        diagnostic_codes("faulty_path_traits_in_scope.fe", disambig_src),
        vec!["2-0011"]
    );
}

#[test]
fn trait_self_paths_agree_between_ordinary_bounds_and_families() {
    let prelude = r#"
mod m {
    pub trait MZero {}
}
mod outer {
    mod hidden {
        pub trait HZero {}
    }
}
enum Opt<T> { None, Some(T) }
struct S {}
struct G<T> {}
type GA<T> = G<T>
struct Box<T> {}
trait Zero {}
trait Marker {}
trait HasHkt {
    type Out: * -> *
    shape Step
}
trait NeedOne<T> {
    type Out: * -> *
}
trait NeedMarker<T: Marker = Self> {}
struct Fam<P: * -> Constraint> {}
struct Req<G: (Constraint)> {}
type Apply<P: * -> Constraint, T> = Req<P<T>>
trait Derive<P: * -> Constraint> {}
"#;

    // `Zero::Self`, `m::MZero::Self`, `Zero::Self::Self`, and `NeedOne<u8>::Self<u8>` denote the
    // trait identically in ordinary bounds and families: valid bounds compile, missing impls fail
    // with `6-0003`, private parent modules fail with `2-0003`, and type mismatches fail with
    // `8-0000` (never silently accepted or `16-0010`).
    for (name, body, expected) in [
        (
            "ord_zero_self_ok",
            "fn f<T: Zero::Self>() {}",
            Vec::<&str>::new(),
        ),
        (
            "fam_zero_self_ok",
            "fn f<T: Derive<trait Zero::Self>>() {}\nfn take(_ x: Fam<trait Zero::Self>) {}",
            vec![],
        ),
        (
            "fam_zero_self_field_and_impl",
            "struct Wrap { f: Fam<trait Zero::Self> }\nimpl Marker for Fam<trait Zero::Self> {}\nfn need<T: Marker>() {}\nfn use_it() { need<Fam<trait Zero>>() }",
            vec![],
        ),
        (
            "fam_zero_self_unsat_bound",
            "fn need<T: Marker>() {}\nfn use_it() { need<Fam<trait Zero::Self>>() }",
            vec!["6-0003"],
        ),
        (
            "fam_zero_self_mismatch",
            "fn take(_ x: Fam<trait Marker>) {}\nfn use_it(_ y: Fam<trait Zero::Self>) { take(y) }",
            vec!["8-0000"],
        ),
        (
            "fam_need_marker_self_goal_wf",
            "fn use_it(_ a: Apply<trait NeedMarker::Self, S>) {}",
            vec!["6-0003"],
        ),
        (
            "fam_mod_zero_self_unsat",
            "fn need<T: Marker>() {}\nfn use_it() { need<Fam<trait m::MZero::Self>>() }",
            vec!["6-0003"],
        ),
        (
            "ord_hidden_zero_self_vis",
            "fn f<T: outer::hidden::HZero::Self>() {}",
            vec!["2-0003"],
        ),
        (
            "fam_hidden_zero_self_vis",
            "fn f<T: Derive<trait outer::hidden::HZero::Self>>() {}",
            vec!["2-0003"],
        ),
        (
            "ord_double_self_ok",
            "fn f<T: Zero::Self::Self>() {}",
            vec![],
        ),
        (
            "fam_double_self_ok",
            "fn f<T: Derive<trait Zero::Self::Self>>() {}",
            vec![],
        ),
        (
            "ord_gen_self_ok",
            "fn f<T: NeedOne<u8>::Self<u8, Out = Opt>>() {}",
            vec![],
        ),
        (
            "fam_gen_self_ok",
            "fn f<T: Derive<trait NeedOne<u8>::Self<u8, Out = Opt>>>() {}",
            vec![],
        ),
        (
            "ord_gen_self_missing_parent_arg",
            "fn f<T: NeedOne::Self<u8, Out = Opt>>() {}",
            vec!["2-0011"],
        ),
        (
            "fam_gen_self_missing_parent_arg",
            "fn f<T: Derive<trait NeedOne::Self<u8, Out = Opt>>>() {}",
            vec!["2-0011"],
        ),
        (
            "fam_trait_assoc_not_trait",
            "type A = Fam<trait HasHkt::Out>",
            vec!["2-0007"],
        ),
        // Closed invalid-without-diagnostic holes on failed parent segments.
        (
            "fam_ga_empty_parent_not_swallowed",
            "type A = Fam<trait GA<>::HasHkt<Out = Opt>>",
            vec!["3-0003"],
        ),
        (
            "fam_box_nosuch_parent_not_swallowed",
            "type A = Fam<trait Box<NoSuch>::HasHkt<Out = Opt>>",
            vec!["2-0002"],
        ),
        (
            "fam_parent_infer_arg",
            "type A = Fam<trait NeedOne<_>::Self<u8>>",
            vec!["3-0094"],
        ),
        (
            "fam_parent_mode_arg",
            "type A = Fam<trait NeedOne<ref>::Self<u8>>",
            vec!["3-0083"],
        ),
        (
            "fam_parent_assoc_bad_kind",
            "type A = Fam<trait HasHkt<Out = u8>::Self>",
            vec!["3-0001"],
        ),
    ] {
        let mut codes = diagnostic_codes(
            &format!("trait_self_parity_{name}.fe"),
            &format!("{prelude}{body}\n"),
        );
        codes.sort();
        assert_eq!(codes, expected, "{name}: got {codes:?}");
    }

    // Failing default on parent `Spin::Self<Out = u8>` matches the ordinary bound
    // twin in both codes and primary spans, and repairing either side leaves only
    // the remaining fault.
    let spin_fam_src = format!(
        "{prelude}trait Spin<const N: usize = {{ loop {{}} }}> {{ type Out: * -> * }}\ntype A = Fam<trait Spin::Self<Out = u8>>\n"
    );
    let spin_ord_src = format!(
        "{prelude}trait Spin<const N: usize = {{ loop {{}} }}> {{ type Out: * -> * }}\nfn f<T: Spin::Self<Out = u8>>() {{}}\n"
    );
    let mut spin_fam_spans = primary_span_texts("trait_self_parity_spin_fam.fe", &spin_fam_src);
    let mut spin_ord_spans = primary_span_texts("trait_self_parity_spin_ord.fe", &spin_ord_src);
    spin_fam_spans.sort();
    spin_ord_spans.sort();
    assert_eq!(
        spin_fam_spans, spin_ord_spans,
        "spin family vs ordinary spans differed: fam={spin_fam_spans:?} ord={spin_ord_spans:?}"
    );
    assert!(
        spin_fam_spans
            .iter()
            .any(|(c, t)| c == "3-0001" && t == "u8")
            && spin_fam_spans
                .iter()
                .any(|(c, t)| c == "3-0026" && t == "{ loop {} }"),
        "spin: got {spin_fam_spans:?}"
    );
    let spin_repaired_out = format!(
        "{prelude}trait Spin<const N: usize = {{ loop {{}} }}> {{ type Out: * -> * }}\ntype A = Fam<trait Spin::Self<Out = Opt>>\n"
    );
    let spin_repaired_out_codes =
        diagnostic_codes("trait_self_parity_spin_repaired_out.fe", &spin_repaired_out);
    assert!(
        spin_repaired_out_codes.iter().all(|c| c == "3-0026")
            && !spin_repaired_out_codes.is_empty(),
        "spin_repaired_out: got {spin_repaired_out_codes:?}"
    );
    let spin_repaired_default = format!(
        "{prelude}trait Spin<const N: usize = {{ 1 }}> {{ type Out: * -> * }}\ntype A = Fam<trait Spin::Self<Out = u8>>\n"
    );
    assert_eq!(
        diagnostic_codes(
            "trait_self_parity_spin_repaired_default.fe",
            &spin_repaired_default
        ),
        vec!["3-0001"]
    );
}

#[test]
fn non_family_infer_or_mode_arg_before_cyclic_assoc_binding_does_not_cycle() {
    for (name, arg, expected_code) in [("infer", "_", "3-0094"), ("mode", "ref", "3-0083")] {
        let source = format!(
            r#"
trait Tr<T> {{
    type Out
}}
fn caller<X: Tr<{arg}, Out = [u8; {{ helper() }}]>>() {{}}
const fn helper() -> usize {{
    let _f = caller<u8>
    1
}}
"#
        );
        let codes = diagnostic_codes(&format!("non_family_{name}_assoc_cycle.fe"), &source);
        assert_eq!(codes, vec![expected_code], "{name}: got {codes:?}");
    }
}

#[test]
fn visibility_and_argument_errors_agree_for_ordinary_bounds_and_families() {
    let prelude = "\
mod m {
    struct Priv {}
    trait PrivOk {}
    trait PrivTakeHkt<F: * -> *> {}
    trait PrivTakeConst<const N: u8> {}
    trait PrivNeedOne<T> {}
    trait PrivFixed<T> {}
    pub trait PubTakeHkt<F: * -> *> {}
    pub trait PubTakeConst<const N: u8> {}
    pub trait PubNeedTwo<A, B> {}
}
mod outer {
    mod hidden {
        pub trait Ok {}
        pub trait TakeHkt<F: * -> *> {}
        pub trait TakeConst<const N: u8> {}
        pub trait NeedOne<T> {}
    }
}
trait Marker {}
struct Fam<P: * -> Constraint> {}
";

    // Every cell pairs an ordinary trait bound with the same trait reference
    // written as a trait family in a signature and in a `where` clause subject:
    // signature and `where`-subject families emit the exact same codes, every
    // family reports trait-path or argument visibility (`2-0003`) alongside
    // any argument or arity fault rather than withholding one behind the other,
    // no wrong program is ever silent, and no diagnostic contains `invalid(`.
    for (name, trait_ref, expected_ord, expected_fam) in [
        (
            "priv_trait_only",
            "m::PrivOk",
            vec!["2-0003"],
            vec!["2-0003"],
        ),
        (
            "priv_trait_wrong_kind",
            "m::PrivTakeHkt<u8>",
            vec!["2-0012"],
            vec!["2-0003", "3-0001"],
        ),
        (
            "priv_trait_wrong_const_ty",
            "m::PrivTakeConst<true>",
            vec!["2-0013"],
            vec!["2-0003", "3-0011"],
        ),
        (
            "priv_trait_missing_arg",
            "m::PrivNeedOne",
            vec!["2-0011"],
            vec!["2-0003", "2-0011"],
        ),
        (
            "priv_trait_unknown_arg",
            "m::PrivFixed<NoSuch>",
            vec!["2-0002"],
            vec!["2-0002", "2-0003"],
        ),
        (
            "priv_parent_only",
            "outer::hidden::Ok",
            vec!["2-0003"],
            vec!["2-0003"],
        ),
        (
            "priv_parent_wrong_kind",
            "outer::hidden::TakeHkt<u8>",
            vec!["2-0012"],
            vec!["2-0003", "3-0001"],
        ),
        (
            "priv_parent_wrong_const_ty",
            "outer::hidden::TakeConst<true>",
            vec!["2-0013"],
            vec!["2-0003", "3-0011"],
        ),
        (
            "priv_parent_missing_arg",
            "outer::hidden::NeedOne",
            vec!["2-0011"],
            vec!["2-0003", "2-0011"],
        ),
        (
            "priv_arg_wrong_kind",
            "m::PubTakeHkt<m::Priv>",
            vec!["2-0003", "2-0012"],
            vec!["2-0003", "3-0001"],
        ),
        (
            "priv_arg_wrong_const_ty",
            "m::PubTakeConst<m::Priv>",
            vec!["2-0003", "2-0013"],
            vec!["2-0003", "3-0012"],
        ),
        (
            "priv_arg_missing_arg",
            "m::PubNeedTwo<m::Priv>",
            vec!["2-0003", "2-0011"],
            vec!["2-0003", "2-0011"],
        ),
    ] {
        let ord_src = format!("{prelude}fn f<T>() where T: {trait_ref} {{}}\n");
        let sig_src = format!("{prelude}fn f(_ x: Fam<trait {trait_ref}>) {{}}\n");
        let where_src =
            format!("{prelude}fn f<T>() where (Fam<trait {trait_ref}>, T): Marker {{}}\n");

        let mut ord = diagnostic_codes(&format!("vis_twin_ord_{name}.fe"), &ord_src);
        let mut sig = diagnostic_codes(&format!("vis_twin_sig_{name}.fe"), &sig_src);
        let mut whr = diagnostic_codes(&format!("vis_twin_where_{name}.fe"), &where_src);
        ord.sort();
        sig.sort();
        whr.sort();

        assert_eq!(ord, expected_ord, "{name} ordinary bound: got {ord:?}");
        assert_eq!(sig, expected_fam, "{name} signature family: got {sig:?}");
        assert_eq!(
            whr, sig,
            "{name} where-subject vs signature: {whr:?} vs {sig:?}"
        );
        assert!(
            sig.iter().any(|c| c == "2-0003"),
            "{name} family must always report visibility: fam={sig:?}"
        );
    }
}

#[test]
fn where_clause_subject_family_faults_with_private_paths_and_no_invalid_text() {
    let prelude = "\
mod m {
    struct Priv {}
    struct PrivBox<T> {}
    trait PrivOk {}
    trait PrivTakeHkt<F: * -> *> {}
    trait PrivTakeConst<const N: u8> {}
    trait PrivFixed<const N: usize> {}
    pub trait PubTakeHkt<F: * -> *> {}
    pub trait PubFixed<const N: usize> {}
}
enum Opt<T> { None, Some(T) }
struct Box<T> {}
trait Marker {}
struct Fam<P: * -> Constraint> {}
";

    // A visibility error on a private parent argument must not hide the parent
    // failure or leak `invalid(` into diagnostics, and a `where` subject
    // family with a private trait reports `2-0003` without suppressing other
    // faults on the subject or its bounds.
    for (name, body, expected) in [
        (
            "failed_parent_private_arg_not_found",
            "fn f<T>() where (Fam<trait Box<m::Priv>::HasHkt>, T): Marker {}",
            vec!["2-0002", "2-0003"],
        ),
        (
            "failed_parent_private_arg_kind_self",
            "fn f<T>() where (Fam<trait m::PubTakeHkt<m::Priv>::Self<Opt>>, T): Marker {}",
            vec!["2-0003", "2-0012"],
        ),
        (
            "failed_parent_private_arg_const_self",
            "fn f<T>() where (Fam<trait m::PubFixed<m::Priv>::Self<1>>, T): Marker {}",
            vec!["2-0003", "2-0013"],
        ),
        (
            "failed_parent_private_arg_kind_self_direct",
            "fn f<T>() where Fam<trait m::PubTakeHkt<m::Priv>::Self<Opt>>: Marker {}",
            vec!["2-0003", "2-0012"],
        ),
        (
            "failed_parent_private_arg_const_self_direct",
            "fn f<T>() where Fam<trait m::PubFixed<m::Priv>::Self<1>>: Marker {}",
            vec!["2-0003", "2-0013"],
        ),
        (
            "failed_private_parent_unknown_arg",
            "fn f<T>() where (Fam<trait m::PrivBox<NoSuch>::Self>, T): Marker {}",
            vec!["2-0002"],
        ),
        (
            "direct_where_subject_private_trait",
            "fn f() where trait m::PrivOk: Marker {}",
            vec!["2-0003", "6-0005"],
        ),
        (
            "private_subject_does_not_suppress_bound_error",
            "fn f<T>() where (Fam<trait m::PrivOk>, T): NoSuchBound {}",
            vec!["2-0002", "2-0003"],
        ),
        (
            "struct_where_subject_priv_kind",
            "struct S<T> where (Fam<trait m::PrivTakeHkt<u8>>, T): Marker {}",
            vec!["2-0003", "3-0001"],
        ),
        (
            "enum_where_subject_priv_const",
            "enum E<T> where (Fam<trait m::PrivTakeConst<true>>, T): Marker { A }",
            vec!["2-0003", "3-0011"],
        ),
        (
            "trait_where_subject_priv_arg_kind",
            "trait Tr<T> where (Fam<trait m::PubTakeHkt<m::Priv>>, T): Marker {}",
            vec!["2-0003", "3-0001"],
        ),
        (
            "impl_where_subject_priv_kind",
            "impl<T> Box<T> where (Fam<trait m::PrivTakeHkt<u8>>, T): Marker {}",
            vec!["2-0003", "3-0001"],
        ),
        (
            "impl_trait_where_subject_priv_const_expected",
            "impl<T> Marker for Box<T> where (Fam<trait m::PrivFixed<u8>>, T): Marker {}",
            vec!["2-0003", "3-0012"],
        ),
        (
            "impl_trait_where_subject_priv_kind",
            "impl<T> Marker for Box<T> where (Fam<trait m::PrivTakeHkt<u8>>, T): Marker {}",
            vec!["2-0003", "3-0001"],
        ),
    ] {
        let mut codes = diagnostic_codes(
            &format!("where_priv_{name}.fe"),
            &format!("{prelude}{body}\n"),
        );
        codes.sort();
        assert_eq!(codes, expected, "{name}: got {codes:?}");
    }
}

#[test]
fn independent_faults_on_trait_families_are_all_reported() {
    let prelude = "\
mod m {
    struct Priv {}
    enum PrivHkt<T> { A(T) }
    trait PrivTrait {}
}
trait Fixed<const N: usize> {}
trait Fixed2<const N: usize, A> {}
trait Two<A, B> {}
trait KindAndConst<F: * -> *, const N: usize> {}
trait NeedOne<T> {}
trait HasShape { shape Step }
trait HasHkt { type Out: * -> * }
trait HasOut { type Out }
trait Marker {}
trait Hkt where Self: * -> * {}
trait Bound<T> {}
struct S {}
struct Box<T> {}
struct Fam<P: * -> Constraint> {}
const fn mk<T>() -> T { loop {} }
";

    // A faulty argument inside a family whose own parameter slot expects a
    // different kind or const reports both faults, once each, on distinct spans.
    {
        let mut db = HirAnalysisTestDb::default();
        let src = format!("{prelude}fn f(_ x: Fam<trait Fixed<(String<32>, u8)>>) {{}}\n");
        let file = db.new_stand_alone("fault_spans.fe".into(), &src);
        let (module, _) = db.top_mod(file);
        let mut passes = initialize_test_analysis_pass();
        let mut pairs: Vec<(String, String)> = passes
            .run_on_module(&db, module)
            .into_iter()
            .map(|diag| {
                let complete = diag.to_complete(&db);
                assert!(!complete.message.contains("invalid("));
                let snippet = complete
                    .sub_diagnostics
                    .first()
                    .and_then(|sub| sub.span.as_ref())
                    .map(|sp| {
                        let start: usize = sp.range.start().into();
                        let end: usize = sp.range.end().into();
                        src[start..end].to_string()
                    })
                    .unwrap_or_default();
                (complete.error_code.to_string(), snippet)
            })
            .collect();
        pairs.sort();
        assert_eq!(
            pairs,
            vec![
                ("3-0012".to_string(), "(String<32>, u8)".to_string()),
                ("3-0033".to_string(), "String<32>".to_string()),
            ]
        );
    }

    for (name, body, expected) in [
        (
            "invalid_arg_and_const_slot_tuple",
            "fn f(_ x: Fam<trait Fixed<(String<32>, u8)>>) {}",
            vec!["3-0012", "3-0033"],
        ),
        (
            "invalid_arg_const_slot_matches_ordinary_twin",
            "fn f(_ x: Fam<trait Fixed<String<32>>>) {}",
            vec!["3-0033"],
        ),
        (
            "two_wrong_arguments",
            "fn f(_ x: Fam<trait Two<NoSuch, String<32>>>) {}",
            vec!["2-0002", "3-0033"],
        ),
        (
            "two_mismatched_explicit_slots",
            "fn f(_ x: Fam<trait KindAndConst<u8, true>>) {}",
            vec!["3-0001", "3-0011"],
        ),
        (
            "own_fault_plus_private_plus_unknown",
            "fn f(_ x: Fam<trait Fixed2<m::Priv, NoSuch>>) {}",
            vec!["2-0002", "2-0003", "3-0012"],
        ),
        (
            "inherited_argument_fault_only",
            "fn f(_ x: Fam<trait NeedOne<NoSuch>>) {}",
            vec!["2-0002"],
        ),
        (
            "where_subject_private_trait_valid_bound",
            "fn f<T>() where (Fam<trait m::PrivTrait>, T): Marker {}",
            vec!["2-0003"],
        ),
        (
            "where_subject_private_trait_kind_mismatch_bound",
            "fn f<T>() where (Fam<trait m::PrivTrait>, T): Hkt {}",
            vec!["2-0003", "6-0002"],
        ),
        (
            "where_subject_fault_and_unknown_bound",
            "fn f() where Fam<trait Fixed<u8>>: NoSuchBound {}",
            vec!["2-0002", "3-0012"],
        ),
        (
            "shape_tuple_with_invalid_and_private_hkt",
            "fn f(_ x: Fam<trait HasShape<Step<ref> = (ref String<32>, ref m::PrivHkt)>>) {}",
            vec!["2-0003", "3-0033"],
        ),
        (
            "assoc_binding_kind_with_invalid_tuple",
            "fn f(_ x: Fam<trait HasHkt<Out = (String<32>, u8)>>) {}",
            vec!["3-0001", "3-0033"],
        ),
        (
            "assoc_binding_kind_with_private_arg",
            "fn f(_ x: Fam<trait HasHkt<Out = m::Priv>>) {}",
            vec!["2-0003", "3-0001"],
        ),
        (
            "failed_parent_own_and_sibling_invalid",
            "fn f(_ x: Fam<trait Fixed2<u8, String<32>>::Self<1, u8>>) {}",
            vec!["2-0013", "3-0033"],
        ),
    ] {
        let mut codes = diagnostic_codes(
            &format!("indep_faults_{name}.fe"),
            &format!("{prelude}{body}\n"),
        );
        codes.sort();
        assert_eq!(codes, expected, "{name}: got {codes:?}");
    }

    // Position consistency: every written-type position reports the same faults
    // for a faulty family, except where generic defaults defer const-capacity
    // evaluation (checked alongside a structural const-slot mismatch).
    for (fam_name, fam_ty, expected) in [
        (
            "invalid_arg_and_const_slot",
            "Fam<trait Fixed<(String<32>, u8)>>",
            vec!["3-0012", "3-0033"],
        ),
        (
            "two_wrong_args",
            "Fam<trait Two<NoSuch, String<32>>>",
            vec!["2-0002", "3-0033"],
        ),
        (
            "own_priv_and_unknown",
            "Fam<trait Fixed2<m::Priv, NoSuch>>",
            vec!["2-0002", "2-0003", "3-0012"],
        ),
        (
            "inherited_only",
            "Fam<trait NeedOne<NoSuch>>",
            vec!["2-0002"],
        ),
    ] {
        for (pos_name, template, extra_expected) in [
            ("param", "fn p(_ x: TY) {}", None),
            ("ret", "fn p() -> TY { loop {} }", None),
            ("field", "struct Holder { x: TY }", None),
            ("alias_rhs", "type A = TY", None),
            ("impl_header", "impl Box<TY> {}", None),
            ("impl_trait", "impl Marker for TY {}", None),
            ("where_subject", "fn p<T>() where (TY, T): Marker {}", None),
            ("bound_arg", "fn p<T: Bound<TY>>() {}", None),
            ("assoc_binding", "fn p<T: HasOut<Out = TY>>() {}", None),
            ("impl_assoc_ty", "impl HasOut for S { type Out = TY }", None),
            ("local_let", "fn p() { let _x: TY = mk() }", None),
            ("const_ty", "const C: TY = mk()", None),
            (
                "generic_default",
                "struct Def<T = TY> {}",
                Some(match fam_name {
                    "invalid_arg_and_const_slot" => vec!["3-0012"],
                    "two_wrong_args" => vec!["2-0002"],
                    _ => expected.clone(),
                }),
            ),
        ] {
            let body = template.replace("TY", fam_ty);
            let mut codes = diagnostic_codes(
                &format!("pos_{fam_name}_{pos_name}.fe"),
                &format!("{prelude}{body}\n"),
            );
            codes.sort();
            let want = extra_expected.unwrap_or_else(|| expected.clone());
            assert_eq!(codes, want, "{fam_name} at {pos_name}: got {codes:?}");
        }
    }
}

#[test]
fn single_traversal_reports_independent_family_faults_without_hiding() {
    let prelude = "\
const ONE: usize = 1
mod m {
    struct Priv {}
    enum PrivHkt<T> { A(T) }
    trait PrivFixed<const N: usize> {}
}
struct S {}
impl S {
    const C: usize = 1
}
struct Box<T> {}
struct Pair<A, B> {}
enum Opt<T> { None, Some(T) }
struct Fam<P: * -> Constraint> {}
trait Marker {}
trait Hkt where Self: * -> * {}
trait NeedOne<T> {}
trait Two<A, B> {}
trait Fixed<const N: usize> {}
trait TwoFixed<const A: usize, const B: usize> {}
trait HasOut { type Out }
trait HasShape { shape Step }
trait TakeShape<shape S> {}
";

    for (name, body, expected) in [
        // Const arguments in type slots are reported in raw aliases and where subjects.
        (
            "raw_alias_const_in_type_slot",
            "type A = Fam<trait NeedOne<1>>",
            vec!["3-0013"],
        ),
        (
            "where_subject_const_in_type_slot",
            "fn f<T>() where (Fam<trait NeedOne<1>>, T): Marker {}",
            vec!["3-0013"],
        ),
        (
            "where_subject_braced_const_in_type_slot",
            "fn f<T>() where (Fam<trait NeedOne<{ 1 }>>, T): Marker {}",
            vec!["3-0013"],
        ),
        // Constants in associated type and shape bindings are never silently accepted.
        (
            "assoc_binding_module_const",
            "fn f(_ x: Fam<trait HasOut<Out = ONE>>) {}",
            vec!["2-0006"],
        ),
        (
            "assoc_binding_inherent_const",
            "fn f(_ x: Fam<trait HasOut<Out = S::C>>) {}",
            vec!["2-0002"],
        ),
        (
            "assoc_binding_const_param",
            "fn f<const N: usize>(_ x: Fam<trait HasOut<Out = N>>) {}",
            vec!["3-0001"],
        ),
        (
            "shape_binding_module_const",
            "fn f(_ x: Fam<trait HasShape<Step<ref> = ref ONE>>) {}",
            vec!["3-0013"],
        ),
        (
            "shape_binding_bare_module_const",
            "type A = trait HasShape<Step<ref> = ONE>",
            vec!["3-0013"],
        ),
        (
            "shape_binding_inherent_const",
            "fn f<T>() where (Fam<trait HasShape<Step<ref> = ref S::C>>, T): Marker {}",
            vec!["3-0013"],
        ),
        (
            "shape_binding_const_param",
            "fn f<const N: usize>(_ x: Fam<trait HasShape<Step<ref> = ref N>>) {}",
            vec!["3-0013"],
        ),
        (
            "shape_binding_mut_bare_ctor",
            "type A = trait HasShape<Step<mut> = Opt>",
            vec!["3-0000"],
        ),
        (
            "shape_binding_mut_ref_ctor",
            "type A = trait HasShape<Step<mut> = ref Opt>",
            vec!["3-0000"],
        ),
        (
            "shape_binding_ref_bare_ctor_no_bogus_mut_grant",
            "type A = trait HasShape<Step<ref> = Opt>",
            vec!["3-0000"],
        ),
        (
            "shape_binding_ref_ref_ctor_no_bogus_mut_grant",
            "type A = trait HasShape<Step<ref> = ref Opt>",
            vec!["3-0000"],
        ),
        // Positional tuple and ADT arguments report every independent child fault.
        (
            "positional_tuple_nosuch_and_str32",
            "fn f(_ x: Fam<trait NeedOne<(NoSuch, String<32>)>>) {}",
            vec!["2-0002", "3-0033"],
        ),
        (
            "positional_tuple_two_nosuch",
            "fn f(_ x: Fam<trait NeedOne<(NoSuch, NoSuch2)>>) {}",
            vec!["2-0002", "2-0002"],
        ),
        (
            "positional_adt_nosuch_and_nested_family",
            "fn f(_ x: Fam<trait NeedOne<Pair<NoSuch, Fam<trait Fixed<u8>>>>>) {}",
            vec!["2-0002", "3-0012"],
        ),
        // Shape mutability grants are not hidden by invalid siblings or mut? parts.
        (
            "shape_grants_mut_with_str32_sibling",
            "fn f(_ x: Fam<trait HasShape<Step<ref> = (mut u8, ref String<32>)>>) {}",
            vec!["3-0033", "6-0039"],
        ),
        (
            "shape_grants_mut_with_nosuch_sibling",
            "fn f(_ x: Fam<trait HasShape<Step<ref> = (mut u8, ref NoSuch)>>) {}",
            vec!["2-0002", "6-0039"],
        ),
        (
            "shape_grants_mut_with_ctor_sibling",
            "fn f(_ x: Fam<trait HasShape<Step<ref> = (mut u8, ref Opt)>>) {}",
            vec!["3-0000", "6-0039"],
        ),
        (
            "shape_grants_mut_with_priv_hkt_sibling",
            "fn f(_ x: Fam<trait HasShape<Step<ref> = (mut u8, ref m::PrivHkt)>>) {}",
            vec!["2-0003", "6-0039"],
        ),
        (
            "shape_maybe_mut_with_mut_sibling",
            "fn f(_ x: Fam<trait HasShape<Step<ref> = (mut? u8, mut u16)>>) {}",
            vec!["3-0085", "6-0039"],
        ),
        (
            "shape_maybe_mut_with_multiple_siblings",
            "fn f(_ x: Fam<trait HasShape<Step<ref> = (mut? u8, ref NoSuch, ref String<32>, ref Opt)>>) {}",
            vec!["2-0002", "3-0000", "3-0033", "3-0085"],
        ),
        // Positional shapes share check_param_product with ordinary bounds.
        (
            "positional_shape_ctor",
            "fn f(_ x: Fam<trait TakeShape<(ref Opt,)>>) {}",
            vec!["3-0000"],
        ),
        (
            "positional_shape_str32_and_ctor",
            "fn f(_ x: Fam<trait TakeShape<(ref String<32>, ref Opt)>>) {}",
            vec!["3-0000", "3-0033"],
        ),
        // Visibility alone leaves the denoted type available for the enclosing kind check
        // (see `has_non_visibility_written_ty_error`), so 3-0000 accompanies 2-0003.
        (
            "positional_shape_priv_hkt",
            "fn f(_ x: Fam<trait TakeShape<(ref m::PrivHkt,)>>) {}",
            vec!["2-0003", "3-0000"],
        ),
        (
            "positional_shape_str32_and_priv_hkt",
            "fn f(_ x: Fam<trait TakeShape<(ref String<32>, ref m::PrivHkt)>>) {}",
            vec!["2-0003", "3-0033"],
        ),
        // Mode and binding errors do not suppress faults in their RHS.
        (
            "shape_without_mode_keeps_rhs_faults",
            "fn f(_ x: Fam<trait HasShape<Step = (NoSuch, String<32>)>>) {}",
            vec!["2-0002", "3-0033", "3-0084"],
        ),
        (
            "mode_on_non_shape_keeps_rhs_fault",
            "fn f(_ x: Fam<trait HasOut<Out<ref> = NoSuch>>) {}",
            vec!["2-0002", "3-0083"],
        ),
        (
            "mode_on_product_matches_shared_shape_check",
            "fn f(_ x: Fam<trait HasShape<Step<ref> = (ref (ref NoSuch, ref String<32>), ref u8)>>) {}",
            vec!["3-0082"],
        ),
        // Unknown bindings do not fabricate a kind mismatch on higher-kinded RHS types.
        (
            "unknown_binding_with_hkt_rhs",
            "fn f(_ x: Fam<trait HasOut<NoSuch = Opt>>) {}",
            vec!["3-0097"],
        ),
        // Unknown and non-trait heads still visit their generic arguments and bindings.
        (
            "non_trait_head_with_str32_arg",
            "fn f(_ x: Fam<trait Box<String<32>>>) {}",
            vec!["2-0007", "3-0033"],
        ),
        (
            "unknown_head_with_str32_arg",
            "fn f(_ x: Fam<trait NoSuch<String<32>>>) {}",
            vec!["2-0002", "3-0033"],
        ),
        (
            "unknown_head_with_str32_binding",
            "fn f(_ x: Fam<trait NoSuch<Out = String<32>>>) {}",
            vec!["2-0002", "3-0033"],
        ),
        // Failed parent segments do not duplicate argument or qualified-type diagnostics.
        (
            "failed_parent_trait_arg_not_found_once",
            "fn f(_ x: Fam<trait Fixed<NoSuch>::Self<1>>) {}",
            vec!["2-0002"],
        ),
        (
            "failed_arg_qualified_type_once",
            "fn f(_ x: Fam<trait Two<<NoSuch as HasOut>::Out, u8>>) {}",
            vec!["2-0002"],
        ),
        (
            "failed_binding_qualified_trait_once",
            "fn f(_ x: Fam<trait HasOut<Out = <u8 as NoSuch>::Out>>) {}",
            vec!["2-0002"],
        ),
        (
            "failed_parent_unapplied_generic_alias",
            "type GA<T> = T\nfn f(_ x: Fam<trait GA::HasOut>) {}",
            vec!["3-0003"],
        ),
        // Identical explicit-slot faults on distinct arguments keep distinct spans.
        (
            "two_same_const_slot_faults",
            "fn f(_ x: Fam<trait TwoFixed<u8, bool>>) {}",
            vec!["3-0012", "3-0012"],
        ),
        (
            "two_same_const_slot_same_type_faults",
            "fn f(_ x: Fam<trait TwoFixed<u8, u8>>) {}",
            vec!["3-0012", "3-0012"],
        ),
        (
            "two_same_const_type_mismatch_faults",
            "fn f(_ x: Fam<trait TwoFixed<true, false>>) {}",
            vec!["3-0011", "3-0011"],
        ),
        // Private trait with invalid const argument reports both faults.
        (
            "private_trait_with_invalid_const_arg",
            "fn f(_ x: Fam<trait m::PrivFixed<u8>>) {}",
            vec!["2-0003", "3-0012"],
        ),
    ] {
        let mut codes = diagnostic_codes(
            &format!("single_traversal_{name}.fe"),
            &format!("{prelude}{body}\n"),
        );
        codes.sort();
        assert_eq!(codes, expected, "{name}: got {codes:?}");
    }

    // Compound where subjects preserve outer kind checks alongside inner family faults
    // (6-0002 / 3-0005 inherit base pretty-printing for compound invalid subjects).
    for (name, body, expected) in [
        (
            "compound_where_subject_hkt_bound",
            "fn f<T>() where (Fam<trait Fixed<u8>>, T): Hkt {}",
            vec!["3-0012", "6-0002"],
        ),
        (
            "compound_where_subject_kind_bound",
            "fn f<T>() where (Fam<trait Fixed<u8>>, T): * -> * {}",
            vec!["3-0005", "3-0012"],
        ),
    ] {
        let mut db = HirAnalysisTestDb::default();
        let file = db.new_stand_alone(
            format!("single_traversal_{name}.fe").into(),
            &format!("{prelude}{body}\n"),
        );
        let (module, _) = db.top_mod(file);
        let mut passes = initialize_test_analysis_pass();
        let mut codes: Vec<_> = passes
            .run_on_module(&db, module)
            .into_iter()
            .map(|diag| diag.to_complete(&db).error_code.to_string())
            .collect();
        codes.sort();
        assert_eq!(codes, expected, "{name}: got {codes:?}");
    }
}

#[test]
fn two_written_unformable_family_goals_in_one_statement_both_report() {
    let prelude = "\
struct Req<G: (Constraint)> {}
type App<P: * -> Constraint, A> = Req<P<A>>
trait K {
    const V: usize
}
trait DivZ<const N: usize = { 1 / Self::V }>: K {}
struct Z {}
impl K for Z {
    const V: usize = 0
}
";
    for (name, body, expected_count) in [
        (
            "single_written_let_no_repeat",
            "fn f() {\n    let _x: App<trait DivZ, Z> = Req {}\n}\n",
            1,
        ),
        (
            "two_written_in_tuple_let_both_report",
            "fn f() {\n    let _p: (App<trait DivZ, Z>, App<trait DivZ, Z>) = (Req {}, Req {})\n}\n",
            2,
        ),
        (
            "two_written_in_closure_params_both_report",
            "fn f() {\n    let _g = |_a: App<trait DivZ, Z>, _b: App<trait DivZ, Z>| {}\n}\n",
            2,
        ),
    ] {
        let mut db = HirAnalysisTestDb::default();
        let file = db.new_stand_alone(
            format!("unformable_stmt_{name}.fe").into(),
            &format!("{prelude}{body}"),
        );
        let (module, _) = db.top_mod(file);
        let mut passes = initialize_test_analysis_pass();
        let diags: Vec<_> = passes
            .run_on_module(&db, module)
            .into_iter()
            .map(|d| d.to_complete(&db))
            .collect();
        let codes: Vec<_> = diags.iter().map(|d| d.error_code.to_string()).collect();
        assert_eq!(codes, vec!["3-0073"; expected_count], "{name}: {codes:?}");
        if expected_count == 2 {
            let spans = |diag: &common::diagnostics::CompleteDiagnostic| {
                diag.sub_diagnostics
                    .iter()
                    .filter_map(|s| s.span.as_ref().map(|sp| sp.range))
                    .collect::<Vec<_>>()
            };
            assert_ne!(
                spans(&diags[0]),
                spans(&diags[1]),
                "{name}: expected distinct written-type spans"
            );
        }
    }
}

#[test]
fn effect_key_and_impl_row_key_paired_nested_family_misuses() {
    let prelude = "\
struct S {}
struct Pair<A, B> {}
struct Fam<P: * -> Constraint> {}
trait Rel<A> {}
trait Two<A, B> {}
trait Tr<A> {}
trait Derive<P: * -> Constraint> {}
trait Derive2<P: * -> Constraint, Q: * -> Constraint> {}
trait Row {
    uses E
    fn run() uses E
}
";
    for (name, key, expected) in [
        (
            "two_in_family_both",
            "Derive<trait Two<NoSuch1, NoSuch2>>",
            vec!["2-0002", "2-0002"],
        ),
        (
            "two_in_family_repair_first",
            "Derive<trait Two<u8, NoSuch2>>",
            vec!["2-0002"],
        ),
        (
            "two_in_family_repair_second",
            "Derive<trait Two<NoSuch1, u8>>",
            vec!["2-0002"],
        ),
        (
            "two_families_in_pair_both",
            "Tr<Pair<Fam<trait Rel<NoSuch1>>, Fam<trait Rel<NoSuch2>>>>",
            vec!["2-0002", "2-0002"],
        ),
        (
            "two_families_in_pair_repair_first",
            "Tr<Pair<Fam<trait Rel<u8>>, Fam<trait Rel<NoSuch2>>>>",
            vec!["2-0002"],
        ),
        (
            "two_families_in_pair_repair_second",
            "Tr<Pair<Fam<trait Rel<NoSuch1>>, Fam<trait Rel<u8>>>>",
            vec!["2-0002"],
        ),
        (
            "two_family_args_both",
            "Derive2<trait Rel<NoSuch1>, trait Rel<NoSuch2>>",
            vec!["2-0002", "2-0002"],
        ),
        (
            "two_family_args_repair_first",
            "Derive2<trait Rel<u8>, trait Rel<NoSuch2>>",
            vec!["2-0002"],
        ),
        (
            "two_family_args_repair_second",
            "Derive2<trait Rel<NoSuch1>, trait Rel<u8>>",
            vec!["2-0002"],
        ),
    ] {
        let fn_src = format!("{prelude}fn f() uses (x: {key}) {{}}\n");
        let mut fn_codes = diagnostic_codes(&format!("eff_key_{name}.fe"), &fn_src);
        fn_codes.sort();
        assert_eq!(fn_codes, expected, "fn uses {name}: {fn_codes:?}");

        let row_src = format!(
            "{prelude}impl Row for S {{\n    uses E = (\n        a: {key},\n    )\n    fn run() uses E {{}}\n}}\n"
        );
        let mut row_codes = diagnostic_codes(&format!("row_key_{name}.fe"), &row_src);
        row_codes.sort();
        assert_eq!(row_codes, expected, "impl row {name}: {row_codes:?}");
    }
}

#[test]
fn qualified_invalid_subject_in_family_matches_base_suppression() {
    let prelude = "\
struct Box<T> {}
trait HasOut { type Out }
trait NeedOne<T> {}
struct Fam<P: * -> Constraint> {}
";
    for (name, fam, ord, expected) in [
        (
            "arg_str32_missing",
            "fn f(_ x: Fam<trait NeedOne<<String<32> as HasOut>::Missing>>) {}",
            "fn f(_ x: <String<32> as HasOut>::Missing) {}",
            vec!["3-0033"],
        ),
        (
            "binding_str32_missing",
            "fn f(_ x: Fam<trait HasOut<Out = <String<32> as HasOut>::Missing>>) {}",
            "fn f(_ x: <String<32> as HasOut>::Missing) {}",
            vec!["3-0033"],
        ),
        (
            "arg_box_nosuch_missing",
            "fn f(_ x: Fam<trait NeedOne<<Box<NoSuch> as HasOut>::Missing>>) {}",
            "fn f(_ x: <Box<NoSuch> as HasOut>::Missing) {}",
            vec!["2-0002"],
        ),
        (
            "binding_box_nosuch_missing",
            "fn f(_ x: Fam<trait HasOut<Out = <Box<NoSuch> as HasOut>::Missing>>) {}",
            "fn f(_ x: <Box<NoSuch> as HasOut>::Missing) {}",
            vec!["2-0002"],
        ),
    ] {
        let fam_codes = diagnostic_codes(
            &format!("qual_inv_fam_{name}.fe"),
            &format!("{prelude}{fam}\n"),
        );
        let ord_codes = diagnostic_codes(
            &format!("qual_inv_ord_{name}.fe"),
            &format!("{prelude}{ord}\n"),
        );
        assert_eq!(fam_codes, expected, "fam {name}: {fam_codes:?}");
        assert_eq!(ord_codes, expected, "ord {name}: {ord_codes:?}");
    }
}

#[test]
fn a_failed_family_path_reports_each_written_operation() {
    let prelude = "struct Fam<F: * -> Constraint> {}
struct Box<T> {}
struct Pair<A, B> {}
enum Opt<T> { None, Some(T) }
type Alias<T> = Box<T>
type AliasPair<A, B> = Pair<A, B>
trait Bound<T> {}
trait Projection<T> { type Item }
trait Good {}
struct Provider {}
impl<T> Bound<T> for Provider {}
struct S {}
trait HasTy { type Ty }
impl HasTy for S { type Ty = usize }
trait NonPlain<T: HasTy<Ty = usize>, const N: T::Ty> {}
trait Known<const N: <S as HasTy>::Ty> {}
trait Split<T: HasTy<Ty = usize>, const N: T::Ty, const M: usize> {}
struct Token<T> {}
enum Choice<T> { A }
impl<T> HasTy for Token<T> { type Ty = Choice<T> }
trait Symbolic<T, const N: <Token<T> as HasTy>::Ty> {}
";
    let mut failures = Vec::new();
    for (source, expected) in [
        ("type A = Fam<trait String<u8>::Missing>", vec!["3-0012"]),
        (
            "type A = Fam<trait Box<String<u8>>::Missing>",
            vec!["3-0012"],
        ),
        ("type A = Fam<trait String<32>::Missing>", vec!["3-0033"]),
        (
            "type A = Fam<trait Box<String<32>>::Missing>",
            vec!["3-0033"],
        ),
        (
            "type A = Fam<trait Pair<String<32>, String<32>>::Missing>",
            vec!["3-0033", "3-0033"],
        ),
        (
            "type A = Fam<trait Pair<String<4>, String<32>>::Missing>",
            vec!["3-0033"],
        ),
        (
            "type A = Fam<trait Pair<String<32>, String<4>>::Missing>",
            vec!["3-0033"],
        ),
        ("type A = Fam<trait Alias::Missing>", vec!["3-0003"]),
        ("type A = Fam<trait Box<Opt>::Missing>", vec!["3-0001"]),
        (
            "type A = Fam<trait Box<String<32>, u8>::Missing>",
            vec!["2-0011", "3-0033"],
        ),
        (
            "type A = Fam<trait Box<Out = String<32>>::Missing>",
            vec!["3-0033", "3-0089"],
        ),
        (
            "type A = Fam<trait String<{ 1 / 0 }>::Missing>",
            vec!["3-0025"],
        ),
        (
            "type A = Fam<trait String<{ core::size_of<String<32>>() }>::Missing>",
            vec!["3-0033"],
        ),
        (
            "type A = Fam<trait String<{ unknown_const }>::Missing>",
            vec!["8-0012"],
        ),
        (
            "type A = Fam<trait AliasPair<NoSuch, String<32>>::Missing>",
            vec!["2-0002", "3-0033"],
        ),
        (
            "type A = Fam<trait Bound<<Box<NoSuch> as Projection<String<32>>>::Item>>",
            vec!["2-0002", "3-0033"],
        ),
        (
            "type A = Fam<trait Alias<String<32>>::Missing<NoSuch>>",
            vec!["2-0002", "3-0033"],
        ),
        ("type A = Fam<trait String<4>::Missing>", vec!["2-0002"]),
        (
            "fn f() uses (key: Bound<Fam<trait Box<NoSuch>::Sub>>) {}",
            vec!["2-0002"],
        ),
        (
            "fn f() uses (key: Bound<Fam<trait String<u8>::Missing>>) {}",
            vec!["3-0012"],
        ),
        (
            "fn f() uses (key: Bound<Fam<trait NonPlain<S, 1>>>) {}",
            vec!["3-0098"],
        ),
        (
            "fn f() {\n    let provider = Provider {}\n    with (Bound<Fam<trait Good>> = provider) {}\n}",
            vec![],
        ),
        (
            "type A = Fam<trait NonPlain<NoSuch, 1>>",
            vec!["2-0002", "3-0098"],
        ),
        (
            "type A = Fam<trait NonPlain<S, { core::size_of<String<32>>() }>>",
            vec!["3-0033", "3-0098"],
        ),
        (
            "type A = Fam<trait NonPlain<S, { 1 / 0 }>>",
            vec!["3-0025", "3-0098"],
        ),
        (
            "type A = Fam<trait Known<{ 1 / 0 }>>",
            vec!["3-0025", "3-0098"],
        ),
        (
            "type A = Fam<trait Split<S, 1, { 1 / 0 }>>",
            vec!["3-0025", "3-0098"],
        ),
        (
            "type A = Fam<trait Known<{ unknown_const }>>",
            vec!["3-0098", "8-0012"],
        ),
        (
            "type A = Fam<trait Symbolic<S, { Choice<S>::A }>>",
            vec!["3-0098"],
        ),
        (
            "type A = Fam<trait Symbolic<S, { Choice<u256>::A }>>",
            vec!["3-0011", "3-0098"],
        ),
        (
            "type A = Fam<trait Symbolic<NoSuch, { Choice<u256>::A }>>",
            vec!["2-0002", "3-0098"],
        ),
        (
            "type A<T> = Fam<trait Symbolic<T, { Choice<T>::A }>>",
            vec!["3-0098"],
        ),
        (
            "type A<T> = Fam<trait Symbolic<T, { Choice<u256>::A }>>",
            vec!["3-0011", "3-0098"],
        ),
        (
            "type A = Fam<trait Split<NoSuch, 1, { 1 / 0 }>>",
            vec!["2-0002", "3-0025", "3-0098"],
        ),
    ] {
        let mut actual =
            diagnostic_codes("written_family_path.fe", &format!("{prelude}{source}\n"));
        actual.sort();
        if actual != expected {
            failures.push(format!("{source}: expected {expected:?}, got {actual:?}"));
        }
    }
    assert!(failures.is_empty(), "{}", failures.join("\n"));
}
#[test]
fn formed_family_types_survive_alias_and_default_expansion() {
    let prelude = "\
trait Bar {}
struct NoBar {}
struct HasBar {}
impl Bar for HasBar {}
trait Foo<T: Bar = Self> {}
struct Req<G: (Constraint)> {}
type App<P: * -> Constraint, A> = Req<P<A>>
type DropArg<P: * -> Constraint, T = App<P, NoBar>> = u8
type Outer<P: * -> Constraint> = DropArg<P>
type Twice<P: * -> Constraint> = (Outer<P>, Outer<P>)
type ThroughDefault<P: * -> Constraint, T = DropArg<P>> = T
struct Adt<P: * -> Constraint, A = DropArg<P>> {}
trait Bound<P: * -> Constraint, A = DropArg<P>> {}
trait Value { const V: u8 }
impl Value for u8 { const V: u8 = 7 }
enum Choice<A> { Item(A) }
type ChoiceAlias<P: * -> Constraint, T = App<P, NoBar>> = Choice<u8>
mod m {
    pub type Nested<P: * -> Constraint> = super::Outer<P>
}
";
    let cases: &[(&str, &[&str])] = &[
        ("type Bad = App<trait Foo, NoBar>", &["6-0003"]),
        ("type Bad = DropArg<trait Foo>", &["6-0003"]),
        (
            "type Bad = DropArg<trait Foo, App<trait Foo, NoBar>>",
            &["6-0003"],
        ),
        ("type Bad = Outer<trait Foo>", &["6-0003"]),
        ("type Bad = Twice<trait Foo>", &["6-0003"]),
        ("type Bad = m::Nested<trait Foo>", &["6-0003"]),
        ("type Bad = ThroughDefault<trait Foo>", &["6-0003"]),
        ("type Bad = Adt<trait Foo>", &["6-0003"]),
        ("fn bad<T: Bound<trait Foo>>() {}", &["6-0003"]),
        ("fn bad<T>() where T: Bound<trait Foo> {}", &["6-0003"]),
        ("fn bad() -> u8 { DropArg<trait Foo>::V }", &["6-0003"]),
        (
            "fn bad() -> u8 { <DropArg<trait Foo> as Value>::V }",
            &["6-0003"],
        ),
        (
            "fn bad(_ x: Choice<u8>) -> u8 { match x { ChoiceAlias<trait Foo>::Item(_) => 1 } }",
            &["6-0003"],
        ),
        (
            "struct Default<const N: u8 = { DropArg<trait Foo>::V }> {}",
            &["6-0003"],
        ),
        ("type Good = DropArg<trait Foo, u8>", &[]),
        ("type Good = Twice<trait Foo<HasBar>>", &[]),
        ("type Good = ThroughDefault<trait Foo<HasBar>>", &[]),
        ("type Good = Adt<trait Foo, u8>", &[]),
        ("fn good<T: Bound<trait Foo, u8>>() {}", &[]),
        (
            "fn good() -> u8 { <DropArg<trait Foo, u8> as Value>::V }",
            &[],
        ),
        (
            "struct Default<const N: u8 = { DropArg<trait Foo, u8>::V }> {}",
            &[],
        ),
        (
            "type DropOrdinary<T = u8> = u8\ntype Good = DropOrdinary",
            &[],
        ),
        (
            "type DropOrdinary<T = u8> = u8\ntype Bad = DropOrdinary<NoSuch>",
            &["2-0002"],
        ),
    ];
    let mut unexpected = Vec::new();
    for &(declaration, expected) in cases {
        let source = format!("{prelude}{declaration}\n");
        let actual = primary_span_texts("formed_family_types.fe", &source);
        if actual
            .iter()
            .map(|(code, _)| code.as_str())
            .collect::<Vec<_>>()
            != expected
        {
            unexpected.push((declaration, actual));
        }
    }
    assert!(unexpected.is_empty(), "{unexpected:#?}");
}

#[test]
fn formed_open_family_receivers_check_structural_bounds() {
    let prelude = "\
trait Bar {}
struct Good {}
impl Bar for Good {}
struct Bad {}
trait Foo<T: Bar> {}
struct Fam<P: * -> Constraint> {}
struct Ticket<F: * -> Constraint, A> {}
type Branch<P: * -> * -> Constraint> = Ticket<P<Bad>, Fam<P<Good>>>
type Valid<P: * -> * -> Constraint> = Ticket<P<Good>, Fam<P<Good>>>
trait Provider { type Argument }
struct Source {}
impl Provider for Source { type Argument = Fam<trait Foo<Good>> }
impl<F: * -> Constraint, A> Ticket<F, A> { fn consume(_ x: A) -> u8 { 7 } }
";
    let cases: &[(&str, &[&str])] = &[
        (
            "type BadType = Ticket<trait Foo<Bad>, Fam<trait Foo<Good>>>",
            &["6-0003"],
        ),
        (
            "fn bad(_ x: Fam<trait Foo<Good>>) -> u8 { Branch::consume(x) }",
            &["6-0003"],
        ),
        (
            "fn bad(_ x: <Source as Provider>::Argument) -> u8 { Branch::consume(x) }",
            &["6-0003"],
        ),
        (
            "type ValidType = Ticket<trait Foo<Good>, Fam<trait Foo<Good>>>",
            &[],
        ),
        (
            "fn good(_ x: Fam<trait Foo<Good>>) -> u8 { Valid::consume(x) }",
            &[],
        ),
        (
            "fn good(_ x: <Source as Provider>::Argument) -> u8 { Valid::consume(x) }",
            &[],
        ),
    ];
    let mut unexpected = Vec::new();
    for &(declaration, expected) in cases {
        let source = format!("{prelude}{declaration}\n");
        let actual = primary_span_texts("formed_open_receivers.fe", &source);
        if actual
            .iter()
            .map(|(code, _)| code.as_str())
            .collect::<Vec<_>>()
            != expected
        {
            unexpected.push((declaration, actual));
        }
    }
    assert!(unexpected.is_empty(), "{unexpected:#?}");
}

#[test]
fn formed_family_types_in_callable_defaults_are_checked_at_the_call() {
    let prelude = "\
trait Bar {}
struct NoBar {}
struct HasBar {}
impl Bar for HasBar {}
trait Foo<T: Bar = Self> {}
struct Fam<P: * -> Constraint> {}
struct Req<G: (Constraint)> {}
type App<P: * -> Constraint, A> = Req<P<A>>
type DropArg<P: * -> Constraint, A = App<P, NoBar>> = u8
fn accept<P: * -> Constraint, T = App<P, NoBar>>() {}
fn inferred<P: * -> Constraint, T = App<P, NoBar>>(_ x: Fam<P>) {}
fn erased<P: * -> Constraint, T = DropArg<P>>() {}
struct Target {}
impl Target {
    fn static_call<P: * -> Constraint, T = App<P, NoBar>>() {}
    fn method_call<P: * -> Constraint, T = DropArg<P>>(self, _ x: Fam<P>) {}
}
trait Invoke {
    fn invoke<P: * -> Constraint, T = App<P, NoBar>>(self) {}
}
impl Invoke for Target {}
";
    let cases: &[(&str, &[&str])] = &[
        ("fn bad() { accept<trait Foo>() }", &["6-0003"]),
        (
            "fn bad() { accept<trait Foo, App<trait Foo, NoBar>>() }",
            &["6-0003"],
        ),
        ("fn bad(_ x: Fam<trait Foo>) { inferred(x) }", &["6-0003"]),
        ("fn bad() { erased<trait Foo>() }", &["6-0003"]),
        ("fn bad() { Target::static_call<trait Foo>() }", &["6-0003"]),
        (
            "fn bad(_ x: Fam<trait Foo>) { Target {}.method_call<trait Foo>(x) }",
            &["6-0003"],
        ),
        (
            "fn bad(_ x: Fam<trait Foo>) { Target {}.method_call(x) }",
            &["6-0003"],
        ),
        (
            "fn bad() { <Target as Invoke>::invoke<trait Foo>(Target {}) }",
            &["6-0003"],
        ),
        ("fn good() { accept<trait Foo, u8>() }", &[]),
        ("fn good(_ x: Fam<trait Foo<HasBar>>) { inferred(x) }", &[]),
        ("fn good() { erased<trait Foo<HasBar>>() }", &[]),
        (
            "fn good() { Target::static_call<trait Foo<HasBar>>() }",
            &[],
        ),
        (
            "fn good(_ x: Fam<trait Foo<HasBar>>) { Target {}.method_call(x) }",
            &[],
        ),
        (
            "fn good() { <Target as Invoke>::invoke<trait Foo<HasBar>>(Target {}) }",
            &[],
        ),
    ];
    let mut unexpected = Vec::new();
    for &(declaration, expected) in cases {
        let source = format!("{prelude}{declaration}\n");
        let actual = primary_span_texts("formed_callable_defaults.fe", &source);
        if actual
            .iter()
            .map(|(code, _)| code.as_str())
            .collect::<Vec<_>>()
            != expected
        {
            unexpected.push((declaration, actual));
        }
    }
    assert!(unexpected.is_empty(), "{unexpected:#?}");
}

#[test]
fn qualified_trait_path_checks_erased_default_types() {
    let prelude = "\
trait Bar {}
struct NoBar {}
struct HasBar {}
impl Bar for HasBar {}
trait Foo<T: Bar = Self> {}
struct Req<G: (Constraint)> {}
type App<P: * -> Constraint, A> = Req<P<A>>
type DropArg<P: * -> Constraint, A = App<P, NoBar>> = u8
trait Bound<P: * -> Constraint, A = DropArg<P>> { type Out }
struct S {}
impl Bound<trait Foo, u8> for S { type Out = u8 }
trait Value<P: * -> Constraint, A = DropArg<P>> { const V: u8 }
impl Value<trait Foo, u8> for S { const V: u8 = 7 }
struct Good {}
impl Bound<trait Foo<HasBar>, u8> for Good { type Out = u8 }
";
    let cases: &[(&str, &[&str])] = &[
        ("type Bad = DropArg<trait Foo>", &["6-0003"]),
        ("type Bad = <S as Bound<trait Foo>>::Out", &["6-0003"]),
        ("type GoodType = <S as Bound<trait Foo, u8>>::Out", &[]),
        (
            "type GoodType = <Good as Bound<trait Foo<HasBar>>>::Out",
            &[],
        ),
        ("fn bad() -> u8 { <S as Value<trait Foo>>::V }", &["6-0003"]),
        ("fn good() -> u8 { <S as Value<trait Foo, u8>>::V }", &[]),
        ("type Bad = <S as Bound<Missing>>::Out", &["2-0002"]),
    ];
    let mut unexpected = Vec::new();
    for &(declaration, expected) in cases {
        let source = format!("{prelude}{declaration}\n");
        let actual = primary_span_texts("qualified_trait_erased_defaults.fe", &source);
        if actual
            .iter()
            .map(|(code, _)| code.as_str())
            .collect::<Vec<_>>()
            != expected
        {
            unexpected.push((declaration, actual));
        }
    }
    assert!(unexpected.is_empty(), "{unexpected:#?}");
}

#[test]
fn trait_path_default_types_use_the_inferred_self() {
    let prelude = "\
trait Bar {}
struct Good {}
impl Bar for Good {}
struct Bad {}
trait Foo<T: Bar = Self> {}
struct Req<G: (Constraint)> {}
type App<P: * -> Constraint, A> = Req<P<A>>
type DropArg<P: * -> Constraint, S, A = App<P, S>> = u8
trait Run<P: * -> Constraint, A = App<P, Self>> { fn run(_ x: Self) }
impl Run<trait Foo> for Good { fn run(_ x: Self) {} }
trait Erased<P: * -> Constraint, A = DropArg<P, Self>> { fn run(_ x: Self) }
impl Erased<trait Foo, u8> for Good { fn run(_ x: Self) {} }
impl Erased<trait Foo, u8> for Bad { fn run(_ x: Self) {} }
";
    let cases: &[(&str, &[&str])] = &[
        ("fn good() { Run<trait Foo>::run(Good {}) }", &[]),
        ("fn good() { <Good as Run<trait Foo>>::run(Good {}) }", &[]),
        (
            "fn good() { Run<trait Foo, App<trait Foo, Good>>::run(Good {}) }",
            &[],
        ),
        ("fn good() { Erased<trait Foo>::run(Good {}) }", &[]),
        ("fn bad() { Erased<trait Foo>::run(Bad {}) }", &["6-0003"]),
        (
            "fn bad() { <Bad as Erased<trait Foo>>::run(Bad {}) }",
            &["6-0003"],
        ),
        ("fn good() { Erased<trait Foo, u8>::run(Bad {}) }", &[]),
    ];
    let mut unexpected = Vec::new();
    for &(declaration, expected) in cases {
        let source = format!("{prelude}{declaration}\n");
        let actual = primary_span_texts("trait_default_inferred_self.fe", &source);
        if actual
            .iter()
            .map(|(code, _)| code.as_str())
            .collect::<Vec<_>>()
            != expected
        {
            unexpected.push((declaration, actual));
        }
    }
    assert!(unexpected.is_empty(), "{unexpected:#?}");
}

#[test]
fn family_goal_checks_erased_defaults_at_its_structural_tier() {
    let prelude = "\
trait Bar {}
struct Good {}
impl Bar for Good {}
struct Bad {}
trait Foo<T: Bar> {}
struct Fam<P: * -> Constraint> {}
struct Req<G: (Constraint)> {}
type App<P: * -> Constraint, A> = Req<P<A>>
type DropBad<P: * -> * -> Constraint, A = Fam<P<Bad>>> = u8
type DropGood<P: * -> * -> Constraint, A = Fam<P<Good>>> = u8
trait BadDefault<P: * -> * -> Constraint, A = DropBad<P>> {}
trait GoodDefault<P: * -> * -> Constraint, A = DropGood<P>> {}
fn bad_default<P: * -> * -> Constraint, A = App<trait BadDefault<P>, u8>>(_ x: Fam<P<Good>>) {}
fn good_default<P: * -> * -> Constraint, A = App<trait GoodDefault<P>, u8>>(_ x: Fam<P<Good>>) {}
";
    for (declaration, expected) in [
        (
            "fn bad(_ x: Fam<trait Foo<Good>>) { bad_default(x) }",
            vec!["6-0003"],
        ),
        (
            "fn good(_ x: Fam<trait Foo<Good>>) { good_default(x) }",
            vec![],
        ),
    ] {
        let source = format!("{prelude}{declaration}\n");
        assert_eq!(
            diagnostic_codes("family_goal_erased_defaults.fe", &source),
            expected,
            "{declaration}",
        );
    }
}

#[test]
fn erased_type_defaults_use_the_completed_generic_arguments() {
    let prelude = "\
trait Tr<U> { type Item }
type Erase<X> = u8
struct S {}
impl Tr<u8> for S { type Item = bool }
impl Tr<u16> for S { type Item = u16 }
";
    assert!(
        diagnostic_codes(
            "erased_forward_projection.fe",
            &format!("{prelude}fn f<T: Tr<U>, X = Erase<T::Item>, U = u8>() {{}}\nfn check() {{ f<S>() }}\nfn explicit() {{ f<S, Erase<<S as Tr<u16>>::Item>, u16>() }}\n"),
        )
        .is_empty()
    );
    assert_eq!(
        diagnostic_codes(
            "explicit_forward_default.fe",
            &format!("{prelude}fn f<T: Tr<U>, X = U, U = u8>() {{}}\n"),
        ),
        vec!["3-0022"]
    );

    let prelude = "\
trait Bar {}
struct NoBar {}
struct HasBar {}
impl Bar for HasBar {}
trait Foo<T: Bar = Self> {}
struct Req<G: (Constraint)> {}
type App<P: * -> Constraint, A> = Req<P<A>>
trait Provider<P: * -> Constraint> { type Item }
struct S {}
impl<P: * -> Constraint> Provider<P> for S { type Item = App<P, NoBar> }
type Erase<X> = u8
fn f<T: Provider<P>, X = Erase<T::Item>, P: * -> Constraint = trait Foo>() {}
";
    for (declaration, expected) in [
        ("fn bad() { f<S>() }", vec!["6-0003"]),
        ("fn good() { f<S, u8, trait Foo>() }", vec![]),
        (
            "fn bad() { f<S, Erase<<S as Provider<trait Foo>>::Item>, trait Foo>() }",
            vec!["6-0003"],
        ),
        (
            "fn good() { f<S, Erase<<S as Provider<trait Foo<HasBar>>>::Item>, trait Foo<HasBar>>() }",
            vec![],
        ),
    ] {
        let source = format!("{prelude}{declaration}\n");
        assert_eq!(
            diagnostic_codes("erased_family_forward_projection.fe", &source),
            expected,
            "{declaration}",
        );
    }
}

#[test]
fn structural_family_defaults_check_projected_erased_operands() {
    let prelude = "\
trait Bar {}
struct Good {}
impl Bar for Good {}
struct Bad {}
trait Foo<T: Bar> {}
struct Fam<P: * -> Constraint> {}
struct Req<G: (Constraint)> {}
type App<P: * -> Constraint, A> = Req<P<A>>
type Erase<T> = u8
trait Provider<P: * -> * -> Constraint> { type Item }
struct BadSource {}
struct GoodSource {}
impl<P: * -> * -> Constraint> Provider<P> for BadSource { type Item = Fam<P<Bad>> }
impl<P: * -> * -> Constraint> Provider<P> for GoodSource { type Item = Fam<P<Good>> }
trait BadDefault<P: * -> * -> Constraint, A = Erase<<BadSource as Provider<P>>::Item>> {}
trait GoodDefault<P: * -> * -> Constraint, A = Erase<<GoodSource as Provider<P>>::Item>> {}
fn bad_default<P: * -> * -> Constraint, A = App<trait BadDefault<P>, u8>>(_ x: Fam<P<Good>>) {}
fn good_default<P: * -> * -> Constraint, A = App<trait GoodDefault<P>, u8>>(_ x: Fam<P<Good>>) {}
";
    for (declaration, expected) in [
        (
            "fn bad(_ x: Fam<trait Foo<Good>>) { bad_default(x) }",
            vec!["6-0003"],
        ),
        (
            "fn good(_ x: Fam<trait Foo<Good>>) { good_default(x) }",
            vec![],
        ),
    ] {
        let source = format!("{prelude}{declaration}\n");
        assert_eq!(
            diagnostic_codes("family_goal_erased_projection.fe", &source),
            expected,
            "{declaration}",
        );
    }
}

#[test]
fn closed_family_defaults_preserve_kind_polymorphism() {
    let source = "\
struct Opt<T> { none: () }
struct Fam<P: * -> Constraint> {}
struct FamHK<P: (* -> *) -> Constraint> {}
struct Req<G: (Constraint)> {}
type App<P: * -> Constraint, A> = Req<P<A>>

trait Functor<const N: usize = 4> where Self: * -> * {}
trait Wrap<F: * -> * = Opt> {}
trait Closed2<A, B = u8> {}
trait Open2<A, B = Self> {}

fn same_hk(_ x: own FamHK<trait Functor>) -> FamHK<trait Functor<4>> { x }
fn same_wrap(_ x: own Fam<trait Wrap>) -> Fam<trait Wrap<Opt>> { x }
fn same_closed2(_ x: own Fam<trait Closed2<bool>>) -> Fam<trait Closed2<bool, u8>> { x }
fn take2<P: * -> * -> Constraint, B, S>(_ r: Req<P<B, S>>) {}
fn call_closed(r: App<trait Closed2<bool>, u16>) { take2(r) }
fn call_explicit(r: App<trait Closed2<bool, u8>, u16>) { take2(r) }
";
    assert_eq!(
        diagnostic_codes("family_closed_defaults_kind_poly.fe", source),
        Vec::<String>::new()
    );

    let open_src = "\
struct Fam<P: * -> Constraint> {}
trait Open2<A, B = Self> {}
fn open_diff(_ x: own Fam<trait Open2<bool>>) -> Fam<trait Open2<bool, u8>> { x }
";
    assert_eq!(
        diagnostic_codes("family_open_defaults_kind_poly.fe", open_src),
        ["8-0000"]
    );
}

#[test]
fn closed_family_defaults_stop_at_self_and_handle_nested_bodies_and_cycles() {
    // Mixed prefix/open defaults: Mix completes A and B, stops at C = Self,
    // and leaves D uncompleted until C is explicitly written.
    let mixed = "\
struct Fam<P: * -> Constraint> {}
trait Mix<A = u8, B = A, C = Self, D = u16> {}
fn ok_prefix(_ x: own Fam<trait Mix>) -> Fam<trait Mix<u8, u8>> { x }
fn ok_tail(_ x: own Fam<trait Mix<u8, u8, bool>>) -> Fam<trait Mix<u8, u8, bool, u16>> { x }
";
    assert_eq!(
        diagnostic_codes("family_mixed_prefix.fe", mixed),
        Vec::<String>::new()
    );
    let mixed_diff = "\
struct Fam<P: * -> Constraint> {}
trait Mix<A = u8, B = A, C = Self, D = u16> {}
fn diff(_ x: own Fam<trait Mix>) -> Fam<trait Mix<u8, u8, bool, u16>> { x }
";
    assert_eq!(
        diagnostic_codes("family_mixed_diff.fe", mixed_diff),
        ["8-0000"]
    );

    // Closed type default containing nested const bodies: no `Self` leak.
    let arr_def = "\
struct Fam<P: * -> Constraint> {}
trait ArrDef<const N: usize, T = [u8; { N + 1 }]> {}
trait ArrDef0<T = [u8; { 1 + 2 }]> {}
trait Tag { const fn v() -> u256 }
impl<const K: usize> Tag for Fam<trait ArrDef<K>> {
    const fn v() -> u256 { 7 }
}
fn same_arr0(_ x: own Fam<trait ArrDef0>) -> Fam<trait ArrDef0<[u8; 3]>> { x }
fn same_arr(_ x: own Fam<trait ArrDef<4>>) -> Fam<trait ArrDef<4, [u8; 5]>> { x }
const V: u256 = Fam<trait ArrDef<4, [u8; 5]>>::v()
";
    assert_eq!(
        diagnostic_codes("family_closed_type_const_body.fe", arr_def),
        Vec::<String>::new()
    );

    // Recursive vs non-cyclic trait-family defaults.
    let cycles_and_non_cyclic = "\
struct Fam<P: * -> Constraint> {}
trait Rec<T = Fam<trait Rec>> {}
trait RecA<T = Fam<trait RecB>> {}
trait RecB<T = Fam<trait RecA>> {}
type A = Fam<trait Rec>
type B = Fam<trait RecA>
trait Base {}
trait Outer<P: * -> Constraint = trait Base> {}
fn same_outer(_ x: own Fam<trait Outer>) -> Fam<trait Outer<trait Base>> { x }
";
    assert_eq!(
        diagnostic_codes("family_cycles_and_non_cyclic.fe", cycles_and_non_cyclic),
        Vec::<String>::new()
    );

    // Dependent closed default fault and Self-guarded fault.
    let dep_faults_ok = "\
struct Req<G: (Constraint)> {}
struct Fam<P: * -> Constraint> {}
type App<P: * -> Constraint, A> = Req<P<A>>
trait DivA<const A: usize, const B: usize = { 1 / (A - 1) }> {}
trait DivSelf<const A: usize, Rhs = Self, const B: usize = { 1 / (A - 1) }> {}
type OkApplied = App<trait DivA<2>, u8>
type OkUnappliedGuarded = Fam<trait DivSelf<1>>
";
    assert_eq!(
        diagnostic_codes("family_closed_dep_ok.fe", dep_faults_ok),
        Vec::<String>::new()
    );
    let dep_fault_bad = "\
struct Req<G: (Constraint)> {}
type App<P: * -> Constraint, A> = Req<P<A>>
trait DivA<const A: usize, const B: usize = { 1 / (A - 1) }> {}
type BadApplied = App<trait DivA<1>, u8>
";
    assert_eq!(
        diagnostic_codes("family_closed_dep_bad.fe", dep_fault_bad),
        ["3-0025"]
    );

    // Non-reducible loop const default matches between direct trait ref,
    // omitted family, and explicit family without Self-capture mismatch.
    let loop_match = "\
struct Req<G: (Constraint)> {}
type App<P: * -> Constraint, A> = Req<P<A>>
struct Fam<P: * -> Constraint> {}
const fn loop_fn(_ n: usize) -> usize {
    var i: usize = 0
    while i < n {
        i += 1
    }
    i
}
trait LoopF<const N: usize, const M: usize = { loop_fn(N) }> {}
trait Check<T, const K: usize> where T: LoopF<K> {}
impl<const K: usize> LoopF<K> for u8 {}
impl<const K: usize> LoopF<K, { loop_fn(K) }> for bool {}
fn same_app<T: LoopF<K>, const K: usize>(
    _ x: own App<trait LoopF<K>, T>,
) -> App<trait LoopF<K, { loop_fn(K) }>, T> {
    x
}
fn same_fam<const K: usize>(_ x: own Fam<trait LoopF<K>>) -> Fam<trait LoopF<K, { loop_fn(K) }>> {
    x
}
type AppliedU8 = App<trait LoopF<3>, u8>
";
    assert_eq!(
        diagnostic_codes("family_closed_loop_match.fe", loop_match),
        Vec::<String>::new()
    );

    // Nested deferred constants in non-const closed defaults and associated bindings
    // of applied trait families are still checked by ground constant demand.
    let nested_non_const_default = "\
struct S<const N: usize> {}
struct Req<G: (Constraint)> {}
type App<P: * -> Constraint, A> = Req<P<A>>
trait Tr<const A: usize, T = S<{ 1 / (A - 1) }>> {}
type Bad = App<trait Tr<1>, u8>
";
    assert_eq!(
        diagnostic_codes(
            "family_applied_nested_non_const_default.fe",
            nested_non_const_default
        ),
        ["3-0025"]
    );

    let assoc_binding_nested_const = "\
struct S<const N: usize> {}
struct Req<G: (Constraint)> {}
type App<P: * -> Constraint, A> = Req<P<A>>
trait TrBinding {
    type Assoc
}
type BadBinding = App<trait TrBinding<Assoc = S<{ 1 / 0 }>>, u8>
";
    assert_eq!(
        diagnostic_codes(
            "family_applied_binding_nested_const.fe",
            assoc_binding_nested_const
        ),
        ["3-0025"]
    );

    // Indirect cycles through struct defaults and type-alias const parameter defaults
    // keep the closed-default check order-independent.
    let indirect_cycles = "\
const fn sz<T>() -> usize { 1 }
struct Fam<P: * -> Constraint> {}
struct Holder<T, U = Fam<trait A>> {}
trait A<T = Holder<u8>> {}
type X1 = Fam<trait A>
type Y1 = Holder<u8>

type Alias<const N: usize = { sz<Fam<trait B>>() }> = [u8; N]
trait B<T = Alias> {}
type X2 = Fam<trait B>
type Y2 = Alias
";
    assert_eq!(
        diagnostic_codes("family_indirect_cycles.fe", indirect_cycles),
        Vec::<String>::new()
    );

    // Closed trait defaults with erased formed_types operands keep explicit-only
    // captures when applied.
    let erased_formed = "\
type Id<const X: usize> = u8
trait Tr<const N: usize, T = Id<{ N + 1 }>> {}
struct Req<G: (Constraint)> {}
type App<P: * -> Constraint, A> = Req<P<A>>
type Use = App<trait Tr<3>, u8>
";
    assert_eq!(
        diagnostic_codes("family_erased_formed_explicit_capture.fe", erased_formed),
        Vec::<String>::new()
    );

    // Missing T stops completion before U can refer back to A.
    let unapplied_ok = "\
struct Fam<P: * -> Constraint> {}
struct Holder<T, U = Fam<trait A>> {}
trait A<F: * -> * -> * = Holder> {}
fn same(_ x: own Fam<trait A>) -> Fam<trait A<Holder>> {
    x
}
";
    assert_eq!(
        diagnostic_codes("family_unapplied_adt_no_cycle.fe", unapplied_ok),
        Vec::<String>::new()
    );

    // Overridden default (Holder<u8, bool> supplies U) does not create a false
    // cycle back to A, whereas omitting U (Holder<u8>) still keeps A's default open.
    let overridden_ok = "\
struct Fam<P: * -> Constraint> {}
struct Holder<T, U = Fam<trait A>> {}
trait A<T = Holder<u8, bool>> {}
fn same(_ x: own Fam<trait A>) -> Fam<trait A<Holder<u8, bool>>> {
    x
}
";
    assert_eq!(
        diagnostic_codes("family_overridden_default_no_cycle.fe", overridden_ok),
        Vec::<String>::new()
    );
    let omitted_still_cyclic = "\
struct Fam<P: * -> Constraint> {}
struct Holder<T, U = Fam<trait A>> {}
trait A<T = Holder<u8>> {}
fn diff(_ x: own Fam<trait A>) -> Fam<trait A<Holder<u8>>> {
    x
}
";
    assert_eq!(
        diagnostic_codes(
            "family_omitted_default_still_cyclic.fe",
            omitted_still_cyclic
        ),
        ["8-0000"]
    );

    // Overridden type-alias default does not create a false cycle back to A.
    let overridden_alias_ok = "\
struct Fam<P: * -> Constraint> {}
type Alias<T = Fam<trait A>> = T
trait A<T = Alias<bool>> {}
fn same(_ x: own Fam<trait A>) -> Fam<trait A<bool>> {
    x
}
";
    assert_eq!(
        diagnostic_codes("family_overridden_alias_no_cycle.fe", overridden_alias_ok),
        Vec::<String>::new()
    );

    // Reentering A with its default explicitly supplied terminates without false cycle.
    let reenter_supplied_ok = "\
struct Fam<P: * -> Constraint> {}
struct Holder<U = Fam<trait A<bool>>> {}
trait A<T = Holder> {}
fn same(_ x: own Fam<trait A>) -> Fam<trait A<Holder>> {
    x
}
";
    assert_eq!(
        diagnostic_codes("family_reenter_supplied_no_cycle.fe", reenter_supplied_ok),
        Vec::<String>::new()
    );

    // Nested trait traversal stops at the first open (Self-dependent) default.
    let stop_at_open_self = "\
struct Fam<P: * -> Constraint> {}
trait B<X = Self, Y = Fam<trait A>> {}
trait A<T = Fam<trait B>> {}
fn same(_ x: own Fam<trait A>) -> Fam<trait A<Fam<trait B>>> {
    x
}
";
    assert_eq!(
        diagnostic_codes("family_stop_at_open_self_default.fe", stop_at_open_self),
        Vec::<String>::new()
    );

    // Supplying the Self-dependent slot makes the subsequent cyclic default reachable.
    let explicit_reaches_later = "\
struct Fam<P: * -> Constraint> {}
trait B<X = Self, Y = Fam<trait A>> {}
trait A<T = Fam<trait B<bool>>> {}
fn diff(_ x: own Fam<trait A>) -> Fam<trait A<Fam<trait B<bool>>>> {
    x
}
";
    assert_eq!(
        diagnostic_codes(
            "family_explicit_reaches_later_default.fe",
            explicit_reaches_later
        ),
        ["8-0000"]
    );
}
