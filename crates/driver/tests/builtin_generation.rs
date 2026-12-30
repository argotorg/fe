use common::InputDb;
use fe_driver::DriverDataBase;
use url::Url;

#[test]
fn builtin_module_generation_respects_provider_stage() {
    let mut db = DriverDataBase::default();
    let url = Url::parse("builtin-std:/src/evm/ops.fe").unwrap();
    let file = db.workspace().get(&db, &url).unwrap();
    let mut source = file.text(&db).to_owned();
    source.push_str(
        r#"
use core::meta::{Code, Generate, Item}
use core::reflect::Reflect

struct QuoteProbe {}
impl Generate for QuoteProbe {
    uses E = ()
    fn generate() -> Code<Item> uses (Reflect) {
        quote { pub const VALUE: u256 = 1 }
    }
}
mod quote_probe with (QuoteProbe)
static_assert(quote_probe::VALUE == 1)
"#,
    );

    let file = db.workspace().update(&mut db, url, source);
    let diags = db.run_on_top_mod(db.top_mod(file));
    assert!(!diags.has_errors(&db), "{}", diags.format_diags(&db));
}

#[test]
fn builtin_core_module_generation_respects_provider_stage() {
    let mut db = DriverDataBase::default();
    let url = Url::parse("builtin-core:/src/option.fe").unwrap();
    let file = db.workspace().get(&db, &url).unwrap();
    let mut source = file.text(&db).to_owned();
    source.push_str(
        r#"
use ingot::meta::{Code, Generate, Item, append, empty}
use ingot::reflect::Reflect

struct QuoteProbe {}
impl Generate for QuoteProbe {
    uses E = ()
    fn generate() -> Code<Item> uses (Reflect) {
        append(empty<Item>(), quote { pub const VALUE: u256 = 1 })
    }
}
mod quote_probe with (QuoteProbe)
static_assert(quote_probe::VALUE == 1)
"#,
    );

    let file = db.workspace().update(&mut db, url, source);
    let diags = db.run_on_top_mod(db.top_mod(file));
    assert!(!diags.has_errors(&db), "{}", diags.format_diags(&db));
}

#[test]
fn builtin_core_derive_respects_provider_stage() {
    let mut db = DriverDataBase::default();
    let url = Url::parse("builtin-core:/src/derive.fe").unwrap();
    let file = db.workspace().get(&db, &url).unwrap();
    let mut source = file.text(&db).to_owned();
    source.push_str(
        r#"
trait ProbeTag {
    fn tag() -> u256
}
struct ProbeProvider {}
impl Derive<trait ProbeTag> for ProbeProvider {
    fn derive(_ subject: Type) -> Code<Item> uses (Reflect) {
        quote { fn tag() -> u256 { 7 } }
    }
}
struct Subject {}
impl ProbeTag for Subject with (ProbeProvider)
static_assert(Subject::tag() == 7)
"#,
    );

    let file = db.workspace().update(&mut db, url, source);
    let diags = db.run_on_top_mod(db.top_mod(file));
    assert!(!diags.has_errors(&db), "{}", diags.format_diags(&db));
}
