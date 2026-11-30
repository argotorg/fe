use std::path::Path;

use fe_hir::test_db::HirAnalysisTestDb;
use test_utils::{fixture_shards, fixtures::Fixture};

fixture_shards!(
    accepts_trait_resolution_conformance_cases,
    concat!(
        env!("CARGO_MANIFEST_DIR"),
        "/test_files/trait_resolution_conformance"
    ),
    "*.fe",
    HirAnalysisTestDb::default,
    accepts_trait_resolution_conformance_cases,
);

fn accepts_trait_resolution_conformance_cases(db: &mut HirAnalysisTestDb, fixture: &Fixture) {
    let path = Path::new(fixture.path());
    let file_name = path.file_name().and_then(|file| file.to_str()).unwrap();
    let file = db.new_stand_alone(file_name.into(), fixture.content());
    crate::prepared_fixture::prepare_generation(db, file);
    let (top_mod, _) = db.top_mod(file);

    db.assert_no_diags(top_mod);
}

// Reading `Foo::N` considers every implementation for `Foo`, including blanket
// implementations of traits that declare no `N`. Those are skipped before their
// where-clauses are proved; their where-clauses (one unsatisfied, one with a
// parameter that only two types could fix, so ambiguous) must not change the
// outcome: the constant of the one trait that declares it is selected, with no
// diagnostic.
#[test]
fn assoc_const_read_ignores_impls_of_traits_without_the_constant() {
    let mut db = HirAnalysisTestDb::default();
    let file = db.new_stand_alone(
        "assoc_const_read_ignores_impls_of_traits_without_the_constant.fe".into(),
        r#"
trait Sized2 {
    const N: usize
}

trait Unrelated {}
trait Unrelated2<U> {}
trait Missing {}
trait Marker {}

struct Foo {}
struct A {}
struct B {}

impl Marker for A {}
impl Marker for B {}

impl Sized2 for Foo {
    const N: usize = 3
}

impl<T> Unrelated for T where T: Missing {}
impl<T, U> Unrelated2<U> for T where U: Marker {}

fn read() -> usize {
    Foo::N
}
"#,
    );
    let (top_mod, _) = db.top_mod(file);

    db.assert_no_diags(top_mod);
}

#[test]
fn cyclic_impl_assoc_type_candidates_terminate() {
    let mut db = HirAnalysisTestDb::default();
    let file = db.new_stand_alone(
        "cyclic_impl_assoc_type_candidates.fe".into(),
        r#"
trait AssocCycle {
    type A
    type B
}

struct AssocCycleStruct {}

impl AssocCycle for AssocCycleStruct {
    type A = Self::B
    type B = Self::A
}
"#,
    );
    let (top_mod, _) = db.top_mod(file);

    let diagnostics = db.run_on_top_mod(top_mod);
    assert!(diagnostics.iter().any(|diagnostic| {
        diagnostic.to_complete(&db).message == "cycle detected while resolving this type"
    }));
}
