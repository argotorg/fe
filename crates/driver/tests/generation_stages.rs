//! The provider's input and the prepared program are two identities of one
//! ingot in one database. The input stage holds the authored text, with each
//! derive header counted as an implementor whose members are not known, and
//! none of the ingot's own plans; the prepared stage holds the program every
//! consumer reads. A dependency has one identity, shared by both stages.
use common::{InputDb, file::File, ingot::Stage};
use fe_driver::{DriverDataBase, generation::prepare_file_in_place};
use hir::{
    analysis::ty::corelib::resolve_lib_type_path,
    hir_def::{ImplTrait, Struct, TopLevelMod},
    lower::map_file_to_mod_in,
};
use salsa::Setter;
use url::Url;

const URL: &str = "file:///tmp/fe-generation-stages.fe";
const SOURCE: &str = "use core::derive::Derive\nuse core::meta::{Code, Item, Record}\n\
    trait Value { const fn value() -> u256 }\n\
    struct Provider {}\n\
    impl Derive<trait Value> for Provider {\n\
    \x20   const fn derive(_ record: Record) -> Code<Item> {\n\
    \x20       quote { const fn value() -> u256 { 1 } }\n\
    \x20   }\n}\n\
    struct S {}\nimpl Value for S with (Provider)\n";

/// A database that holds `SOURCE` prepared in place: the plans are in the
/// database, and both stages of the file can be read.
fn prepared() -> (DriverDataBase, File) {
    let mut db = DriverDataBase::default();
    let file = db
        .workspace()
        .touch(&mut db, Url::parse(URL).unwrap(), Some(SOURCE.into()));
    let file = prepare_file_in_place(&mut db, file).expect("the source prepares");
    assert!(!db.generation_inputs().requests(&db).is_empty());
    (db, file)
}

/// The struct `name` declared in `module`.
fn named_struct<'db>(db: &'db DriverDataBase, module: TopLevelMod<'db>, name: &str) -> Struct<'db> {
    module
        .all_structs(db)
        .iter()
        .copied()
        .find(|s| s.name(db).to_opt().is_some_and(|n| n.data(db) == name))
        .expect("the file declares the struct")
}

/// The header of `module` that has a derive provider.
fn derive_header<'db>(db: &'db DriverDataBase, module: TopLevelMod<'db>) -> ImplTrait<'db> {
    module
        .all_impl_traits(db)
        .iter()
        .copied()
        .find(|header| header.derive_provider(db).is_some())
        .expect("the file writes a derive header")
}

#[test]
fn stages_share_dependencies_and_separate_the_requesting_ingot() {
    let (db, file) = prepared();
    let prepared = db.top_mod(file);
    let input = map_file_to_mod_in(&db, file, Stage::ProviderInput);
    assert_ne!(prepared, input);
    let (prepared_ingot, input_ingot) = (prepared.ingot(&db), input.ingot(&db));
    assert_ne!(prepared_ingot, input_ingot);
    assert_eq!(prepared_ingot.base(&db), input_ingot.base(&db));
    assert_eq!(prepared_ingot.stage(&db), Stage::Prepared);
    assert_eq!(input_ingot.stage(&db), Stage::ProviderInput);

    assert_ne!(
        named_struct(&db, prepared, "S"),
        named_struct(&db, input, "S")
    );

    let record = resolve_lib_type_path(&db, prepared.scope(), "core::meta::Record");
    assert!(record.is_some());
    assert_eq!(
        record,
        resolve_lib_type_path(&db, input.scope(), "core::meta::Record")
    );
}

#[test]
fn the_input_stage_reads_no_plan_of_its_ingot() {
    let (mut db, file) = prepared();
    let methods = |module: hir::hir_def::TopLevelMod<'_>, db: &DriverDataBase| -> Vec<String> {
        derive_header(db, module)
            .methods(db)
            .map(|method| {
                method
                    .name(db)
                    .to_opt()
                    .map(|name| name.data(db).to_string())
                    .expect("a named method")
            })
            .collect()
    };
    let prepared = db.top_mod(file);
    let input = map_file_to_mod_in(&db, file, Stage::ProviderInput);
    assert_eq!(methods(prepared, &db), ["value"]);
    assert!(methods(input, &db).is_empty());
    assert!(*hir::analysis::name_resolution::ingot_has_generated_items(
        &db,
        prepared.ingot(&db)
    ));
    assert!(!*hir::analysis::name_resolution::ingot_has_generated_items(
        &db,
        input.ingot(&db)
    ));

    // Removing every plan does not change what the input stage holds.
    let with_plans = format!("{:?}", input.scope_graph(&db));
    db.generation_inputs().set_requests(&mut db).to(vec![]);
    let input = map_file_to_mod_in(&db, file, Stage::ProviderInput);
    assert_eq!(with_plans, format!("{:?}", input.scope_graph(&db)));
}
