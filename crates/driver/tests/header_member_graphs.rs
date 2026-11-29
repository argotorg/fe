//! What each accessor shows for the members that the provider of a derive
//! header writes: the module's items in order, each header's edges, types,
//! constants and methods, the first generation error, and where a generated
//! member's name and body resolve in the source. The expected texts pin the
//! observable result of lowering a header's members, whichever scope graph
//! holds them.
use common::InputDb;
use fe_driver::{
    DriverDataBase,
    generation::{GenerationError, prepare_file, prepare_ingots},
};
use hir::{
    hir_def::{
        ItemKind, TopLevelMod,
        scope_graph::{EdgeKind, ScopeId},
    },
    span::LazySpan,
};
use url::Url;

const URL: &str = "file:///tmp/header-member-graphs.fe";

fn input(source: &str) -> (DriverDataBase, common::file::File) {
    let mut db = DriverDataBase::default();
    let file = db
        .workspace()
        .touch(&mut db, Url::parse(URL).unwrap(), Some(source.into()));
    (db, file)
}

/// The prepared view of a standalone source.
fn prepared(source: &str) -> DriverDataBase {
    let (db, file) = input(source);
    prepare_file(&db, file)
        .unwrap_or_else(|error| panic!("{}", error.cause))
        .expect("a prepared view")
}

fn module_of(db: &DriverDataBase) -> TopLevelMod<'_> {
    let file = db
        .workspace()
        .get(db, &Url::parse(URL).unwrap())
        .expect("the source file");
    db.top_mod(file)
}

fn check(name: &str, actual: &str, expected: &str) {
    assert!(
        actual == expected,
        "{name} changed\n--- actual ---\n{actual}\n--- expected ---\n{expected}\n--- end ---"
    );
}

/// An item as a short line: its kind and name, or the first line of its
/// source when it has no name.
fn describe<'db>(db: &'db DriverDataBase, item: ItemKind<'db>) -> String {
    let kind = item.kind_name();
    if let Some(name) = item.name(db) {
        return format!("{kind} {}", name.data(db));
    }
    if matches!(item, ItemKind::Body(_)) {
        return "body".to_string();
    }
    let site = match item {
        ItemKind::ImplTrait(implementation) => implementation
            .short_form_derive_site(db)
            .map(|(_, slot)| format!(" [slot {slot}]"))
            .unwrap_or_default(),
        _ => String::new(),
    };
    let text = item.span().resolve(db).map_or_else(
        || "?".to_string(),
        |span| {
            let text = span.file.text(db);
            let line = text[usize::from(span.range.start())..usize::from(span.range.end())]
                .lines()
                .next()
                .unwrap_or("")
                .trim()
                .to_string();
            line.chars().take(56).collect()
        },
    );
    format!("{kind} `{text}`{site}")
}

fn scope_label<'db>(db: &'db DriverDataBase, scope: ScopeId<'db>) -> String {
    match scope {
        ScopeId::Item(item) => describe(db, item),
        other => format!(
            "{} {}",
            other.kind_name(),
            other.name(db).map_or("_", |name| name.data(db).as_str())
        ),
    }
}

fn edge_label(db: &DriverDataBase, kind: EdgeKind<'_>) -> String {
    match kind {
        EdgeKind::Lex(_) => "lex".to_string(),
        EdgeKind::Mod(edge) => format!("mod {}", edge.0.data(db)),
        EdgeKind::Type(edge) => format!("type {}", edge.0.data(db)),
        EdgeKind::Trait(edge) => format!("trait {}", edge.0.data(db)),
        EdgeKind::TraitType(edge) => format!("trait-type {}", edge.0.data(db)),
        EdgeKind::GenericParam(edge) => format!("generic {}", edge.0.data(db)),
        EdgeKind::Value(edge) => format!("value {}", edge.0.data(db)),
        EdgeKind::Impl(edge) => format!("impl {}", edge.0.data(db)),
        EdgeKind::Field(edge) => format!("field {}", edge.0.data(db)),
        EdgeKind::Variant(edge) => format!("variant {}", edge.0.data(db)),
        EdgeKind::Super(_) => "super".to_string(),
        EdgeKind::Ingot(_) => "ingot".to_string(),
        EdgeKind::Self_(_) => "self".to_string(),
        EdgeKind::SelfTy(_) => "Self".to_string(),
        EdgeKind::Anon(_) => "anon".to_string(),
    }
}

fn names<'db>(
    db: &'db DriverDataBase,
    names: impl Iterator<Item = Option<hir::hir_def::IdentId<'db>>>,
) -> String {
    let names: Vec<_> = names
        .map(|name| name.map_or("_".to_string(), |name| name.data(db).to_string()))
        .collect();
    format!("[{}]", names.join(", "))
}

fn render_edges<'db>(db: &'db DriverDataBase, scope: ScopeId<'db>, out: &mut String) {
    out.push_str("    edges:\n");
    for edge in scope.edges(db) {
        out.push_str(&format!(
            "      {} -> {}\n",
            edge_label(db, edge.kind),
            scope_label(db, edge.dest)
        ));
    }
}

/// Every header of the module, whatever scope graph holds its members: the
/// module's items in order, then for each header its edges, types, constants,
/// methods and children, and the module's trait implementations.
fn render_module(db: &DriverDataBase) -> String {
    let module = module_of(db);
    let mut out = String::from("items:\n");
    let items = module.all_items(db);
    for item in items {
        out.push_str(&format!("  {}\n", describe(db, *item)));
    }
    for item in items {
        match *item {
            ItemKind::ImplTrait(header)
                if header.derive_provider(db).is_some()
                    || header.short_form_derive_site(db).is_some() =>
            {
                out.push_str(&format!("trait header {}\n", describe(db, *item)));
                render_edges(db, header.scope(), &mut out);
                out.push_str(&format!(
                    "    types: {}\n",
                    names(db, header.assoc_types(db).map(|ty| ty.name(db)))
                ));
                out.push_str(&format!(
                    "    consts: {}\n",
                    names(db, header.assoc_consts(db).map(|c| c.name(db)))
                ));
                out.push_str(&format!(
                    "    methods: {}\n",
                    names(db, header.methods(db).map(|func| func.name(db).to_opt()))
                ));
                let children: Vec<_> = header
                    .children_non_nested(db)
                    .map(|child| describe(db, child))
                    .collect();
                out.push_str(&format!("    children: {children:?}\n"));
            }
            ItemKind::Impl(header) if header.derive_provider(db).is_some() => {
                out.push_str(&format!("inherent header {}\n", describe(db, *item)));
                render_edges(db, header.scope(), &mut out);
                out.push_str(&format!(
                    "    consts: {}\n",
                    names(db, header.hir_consts(db).iter().map(|c| c.name.to_opt()))
                ));
                out.push_str(&format!(
                    "    methods: {}\n",
                    names(db, header.funcs(db).map(|func| func.name(db).to_opt()))
                ));
                let children: Vec<_> = header
                    .children_non_nested(db)
                    .map(|child| describe(db, child))
                    .collect();
                out.push_str(&format!("    children: {children:?}\n"));
            }
            _ => {}
        }
    }
    out.push_str("impl traits:\n");
    for implementation in module.all_impl_traits(db) {
        out.push_str(&format!("  {}\n", describe(db, (*implementation).into())));
    }
    out.push_str("impls:\n");
    for implementation in module.all_impls(db) {
        out.push_str(&format!("  {}\n", describe(db, (*implementation).into())));
    }
    out
}

const WRITTEN_HEADERS: &str = r#"use core::derive::{Derive, DeriveInherent}
use core::meta::{Code, Item, Record}

trait Facts {
    type Tag
    const LIMIT: u256
    fn tally(self) -> u256
}
trait Inner {
    const fn m(self) -> u256
}
trait Report {
    const fn payload_bits() -> u256
}

struct Writes {}
impl Derive<trait Facts> for Writes {
    const fn derive(_ record: Record) -> Code<Item> {
        quote {
            type Tag = u8
            const LIMIT: u256 = 7
            fn tally(self) -> u256 {
                impl Inner for Target { const fn m(self) -> u256 { 2 } }
                1
            }
        }
    }
}

struct Scaled<const K: u256> {}
impl<const K: u256> Derive<trait Report> for Scaled<K> {
    const fn derive(_ record: Record) -> Code<Item> {
        let k = K
        quote { const fn payload_bits() -> u256 { ${k} } }
    }
}

struct Inh {}
impl DeriveInherent for Inh {
    const fn derive(_ record: Record) -> Code<Item> {
        quote {
            pub const SCALE: u256 = 3
            pub fn scaled() -> u256 { 3 }
        }
    }
}

struct ScaledInh<const K: u256> {}
impl<const K: u256> DeriveInherent for ScaledInh<K> {
    const fn derive(_ record: Record) -> Code<Item> {
        let k = K
        quote {
            pub const WIDTH: u256 = ${k}
            pub fn widened() -> u256 { ${k} }
        }
    }
}

struct Target { x: u256 }
struct Plain { x: u8 }
struct Packet { id: u256 }
struct Crate { id: u256 }

impl Facts for Target with (Writes)
impl Report for Plain with (Scaled<10>)
impl Packet with (Inh)
impl Crate with (ScaledInh<20>)
"#;

#[test]
fn module_items_and_header_edges() {
    let db = prepared(WRITTEN_HEADERS);
    check(
        "module_items_and_header_edges",
        &render_module(&db),
        EXPECTED_WRITTEN,
    );
}

const SHORT_FORMS: &str = r#"
#[abi]
pub struct Ping { pub v: u256 }

msg Requests {
    #[selector = 0x01020304]
    Empty {} -> u256,
    #[selector = 0x01020305]
    Value { amount: u256 } -> u256,
}

#[event]
pub struct Swap {
    #[indexed]
    pub trader: u256,
    pub amount: u256,
}
"#;

#[test]
fn short_form_headers() {
    let db = prepared(SHORT_FORMS);
    check("short_form_headers", &render_module(&db), EXPECTED_SHORT);
}

const CALLABLE_HEADERS: &str = r#"use core::derive::Derive
use core::functional::{Fn, FnMut}
use core::meta::{Code, Item, Record}

struct Calls {}
impl Derive<trait Fn(u256) -> u256> for Calls {
    const fn derive(_ record: Record) -> Code<Item> {
        quote { const fn call(self, _ x: u256) -> u256 { x * 3 } }
    }
}
struct CallsMut {}
impl Derive<trait FnMut(u256) -> u256> for CallsMut {
    const fn derive(_ record: Record) -> Code<Item> {
        quote { const fn call_mut(mut self, _ x: u256) -> u256 { x * 2 } }
    }
}
struct Triple {}
impl Fn(u256) -> u256 for Triple with (Calls)
struct Double {}
impl FnMut(u256) -> u256 for Double with (CallsMut)
"#;

fn trait_header_types(db: &DriverDataBase) -> String {
    let mut out = String::new();
    for header in module_of(db).all_impl_traits(db) {
        if header.derive_provider(db).is_none() {
            continue;
        }
        out.push_str(&format!(
            "{}: types {}\n",
            describe(db, (*header).into()),
            names(db, header.assoc_types(db).map(|ty| ty.name(db)))
        ));
    }
    out
}

#[test]
fn callable_header_outputs() {
    let mut out = trait_header_types(&prepared(CALLABLE_HEADERS));
    out.push_str("--- open Out\n");
    // The `Out` left open in the header and supplied by the provider replaces
    // the written one; the provider's types come first.
    let open = CALLABLE_HEADERS
        .replace(
            "quote { const fn call(self",
            "quote { type Out = u256\n const fn call(self",
        )
        .replace(
            "impl Derive<trait Fn(u256) -> u256> for Calls",
            "impl Derive<trait Fn(u256) -> _> for Calls",
        )
        .replace(
            "impl Fn(u256) -> u256 for Triple",
            "impl Fn(u256) -> _ for Triple",
        );
    out.push_str(&trait_header_types(&prepared(&open)));
    check("callable_header_outputs", &out, EXPECTED_CALLABLE);
}

const BAD_PROVIDERS: &str = r#"use core::derive::{Derive, DeriveInherent}
use core::meta::{Code, Item, Record}

struct BadImpl {}
impl DeriveInherent for BadImpl {
    const fn derive(_ record: Record) -> Code<Item> {
        quote {
            impl Packet { fn bad() -> u256 { 1 } }
        }
    }
}
struct BadImplToo {}
impl DeriveInherent for BadImplToo {
    const fn derive(_ record: Record) -> Code<Item> {
        quote {
            impl Other { fn worse() -> u256 { 2 } }
        }
    }
}
struct Packet { id: u256 }
struct Other { id: u256 }
"#;

fn refusal(headers: &str) -> (GenerationError, String) {
    let source = format!("{BAD_PROVIDERS}{headers}");
    let (db, file) = input(&source);
    match prepare_file(&db, file) {
        Err(error) => (error, source),
        Ok(view) => panic!(
            "a member that is no function or constant must be refused; prepared: {}",
            view.is_some()
        ),
    }
}

#[test]
fn first_generation_error() {
    let mut out = String::new();
    for headers in [
        "impl Packet with (BadImpl)\nimpl Other with (BadImplToo)\n",
        "impl Other with (BadImplToo)\nimpl Packet with (BadImpl)\n",
    ] {
        let (error, source) = refusal(headers);
        let range = usize::from(error.range.start())..usize::from(error.range.end());
        out.push_str(&format!(
            "{} {}..{} `{}`\n{}\n",
            error.file,
            range.start,
            range.end,
            &source[range.clone()],
            error.cause
        ));
    }
    check("first_generation_error", &out, EXPECTED_ERRORS);
}

/// The resolved file and range of a generated member's name and body.
fn member_spans<'db>(db: &'db DriverDataBase, module: TopLevelMod<'db>, name: &str) -> String {
    let function = module
        .all_funcs(db)
        .iter()
        .copied()
        .find(|function| {
            function
                .name(db)
                .to_opt()
                .is_some_and(|ident| ident.data(db) == name)
                && function.scope().is_published(db)
        })
        .unwrap_or_else(|| panic!("missing generated function `{name}`"));
    let show = |span: Option<common::diagnostics::Span>| {
        let span = span.expect("the member resolves in the source");
        let url = span.file.url(db).expect("a file with a url");
        let text = span.file.text(db);
        let start = usize::from(span.range.start());
        let end = usize::from(span.range.end());
        let tail = url.path().rsplit('/').next().unwrap_or("").to_string();
        format!(
            "{tail} {start}..{end} `{}`",
            text[start..end].replace('\n', " ")
        )
    };
    let body = function.body(db).expect("a generated function has a body");
    format!(
        "{name}: name {}\n{name}: body {}\n",
        show(function.span().name().resolve(db)),
        show(body.span().resolve(db)),
    )
}

#[test]
fn generated_member_spans() {
    let db = prepared(WRITTEN_HEADERS);
    let module = module_of(&db);
    let mut out = String::new();
    for name in ["tally", "payload_bits", "scaled", "widened"] {
        out.push_str(&member_spans(&db, module, name));
    }
    // A provider written in a nested module of the same file.
    let nested = r#"use core::derive::{Derive, DeriveInherent}
use core::meta::{Code, Item, Record, field_count}
mod author {
    use core::derive::{Derive, DeriveInherent}
    use core::meta::{Code, Item, Record, field_count}
    const fn boost(_ n: usize) -> u256 { n as u256 + 40 }
    pub struct Make {}
    impl DeriveInherent for Make {
        const fn derive(_ record: Record) -> Code<Item> {
            let n = field_count(record)
            quote { pub const fn generated_count() -> u256 { boost(${n}) } }
        }
    }
}
struct Pair { first: u256, second: bool }
impl Pair with (author::Make)
"#;
    let db = prepared(nested);
    out.push_str(&member_spans(&db, module_of(&db), "generated_count"));
    check("generated_member_spans", &out, EXPECTED_SPANS);
}

// ---- A provider written in a dependency ---------------------------------

const ROOT: &str = "file:///tmp/header-member-graphs/";

fn url(path: &str) -> Url {
    Url::parse(&format!("{ROOT}{path}")).unwrap()
}

#[test]
fn generated_member_spans_of_a_dependency_provider() {
    let lib = "use core::derive::{Derive, DeriveInherent}
use core::meta::{Record, Code, Item, field_count}
const fn boost(_ n: usize) -> u256 { n as u256 + 40 }
pub struct Make {}
impl DeriveInherent for Make {
    const fn derive(_ record: Record) -> Code<Item> {
        let n = field_count(record)
        quote { pub const fn generated_count() -> u256 { boost(${n}) } }
    }
}
";
    let app = "pub struct Pair { a: u256, b: u256 }
impl Pair with (lib::Make)
pub const fn run() -> u256 { Pair::generated_count() }
";
    let files = [
        (
            "lib/fe.toml",
            "[ingot]\nname = \"lib\"\nversion = \"0.1.0\"\n".to_string(),
        ),
        ("lib/src/lib.fe", lib.to_string()),
        (
            "app/fe.toml",
            "[ingot]\nname = \"app\"\nversion = \"0.1.0\"\n\n[dependencies]\nlib = { path = \"../lib\" }\n"
                .to_string(),
        ),
        ("app/src/lib.fe", app.to_string()),
    ];
    let mut db = DriverDataBase::default();
    for (path, text) in &files {
        db.workspace().update(&mut db, url(path), text.clone());
    }
    let view = prepare_ingots(&db, &[url("app/")])
        .unwrap_or_else(|error| panic!("{}", error.cause))
        .expect("a prepared view");
    let file = view
        .workspace()
        .get(&view, &url("app/src/lib.fe"))
        .expect("the app source");
    let module = view.top_mod(file);
    let mut out = member_spans(&view, module, "generated_count");
    out.push_str(&format!(
        "items: {:?}\n",
        module
            .all_items(&view)
            .iter()
            .map(|item| describe(&view, *item))
            .collect::<Vec<_>>()
    ));
    check(
        "generated_member_spans_of_a_dependency_provider",
        &out,
        EXPECTED_DEPENDENCY_SPANS,
    );
}

const EXPECTED_WRITTEN: &str = r####"items:
  mod header-member-graphs
  use `?`
  use `?`
  use `use core::derive::{Derive, DeriveInherent}`
  use `use core::derive::{Derive, DeriveInherent}`
  use `use core::meta::{Code, Item, Record}`
  use `use core::meta::{Code, Item, Record}`
  use `use core::meta::{Code, Item, Record}`
  trait Facts
  fn tally
  trait Inner
  fn m
  trait Report
  fn payload_bits
  struct Writes
  impl trait `impl Derive<trait Facts> for Writes {`
  fn derive
  body
  struct Scaled
  impl trait `impl<const K: u256> Derive<trait Report> for Scaled<K> {`
  fn derive
  body
  struct Inh
  impl trait `impl DeriveInherent for Inh {`
  fn derive
  body
  struct ScaledInh
  impl trait `impl<const K: u256> DeriveInherent for ScaledInh<K> {`
  fn derive
  body
  struct Target
  struct Plain
  struct Packet
  struct Crate
  impl trait `impl Facts for Target with (Writes)`
  body
  fn tally
  body
  impl trait `impl Inner for Target { const fn m(self) -> u256 { 2 } }`
  fn m
  body
  impl trait `impl Report for Plain with (Scaled<10>)`
  fn payload_bits
  body
  body
  impl `impl Packet with (Inh)`
  body
  fn scaled
  body
  impl `impl Crate with (ScaledInh<20>)`
  body
  fn widened
  body
  body
trait header impl trait `impl Facts for Target with (Writes)`
    edges:
      anon -> body
      value tally -> fn tally
      lex -> mod header-member-graphs
      Self -> impl trait `impl Facts for Target with (Writes)`
    types: [Tag]
    consts: [LIMIT]
    methods: [tally]
    children: ["body", "fn tally"]
trait header impl trait `impl Report for Plain with (Scaled<10>)`
    edges:
      value payload_bits -> fn payload_bits
      anon -> body
      lex -> mod header-member-graphs
      Self -> impl trait `impl Report for Plain with (Scaled<10>)`
    types: []
    consts: []
    methods: [payload_bits]
    children: ["fn payload_bits", "body"]
inherent header impl `impl Packet with (Inh)`
    edges:
      anon -> body
      value scaled -> fn scaled
      lex -> mod header-member-graphs
      value SCALE -> associated const SCALE
      Self -> impl `impl Packet with (Inh)`
    consts: [SCALE]
    methods: [scaled]
    children: ["body", "fn scaled"]
inherent header impl `impl Crate with (ScaledInh<20>)`
    edges:
      anon -> body
      value widened -> fn widened
      anon -> body
      lex -> mod header-member-graphs
      value WIDTH -> associated const WIDTH
      Self -> impl `impl Crate with (ScaledInh<20>)`
    consts: [WIDTH]
    methods: [widened]
    children: ["body", "fn widened", "body"]
impl traits:
  impl trait `impl Derive<trait Facts> for Writes {`
  impl trait `impl<const K: u256> Derive<trait Report> for Scaled<K> {`
  impl trait `impl DeriveInherent for Inh {`
  impl trait `impl<const K: u256> DeriveInherent for ScaledInh<K> {`
  impl trait `impl Facts for Target with (Writes)`
  impl trait `impl Inner for Target { const fn m(self) -> u256 { 2 } }`
  impl trait `impl Report for Plain with (Scaled<10>)`
impls:
  impl `impl Packet with (Inh)`
  impl `impl Crate with (ScaledInh<20>)`
"####;

const EXPECTED_SHORT: &str = r####"items:
  mod header-member-graphs
  use `?`
  use `?`
  struct Ping
  impl trait `#[abi]`
  body
  body
  fn payload_size
  body
  impl trait `#[abi]` [slot 0]
  fn payload_end
  body
  fn payload_end_with_input_len
  body
  impl trait `#[abi]` [slot 1]
  fn encode
  body
  impl trait `#[abi]` [slot 2]
  body
  fn decode_payload
  body
  fn decode_from_prechecked_head
  body
  impl trait `#[abi]`
  body
  impl trait `#[abi]`
  fn read
  body
  impl trait `#[abi]`
  mod Requests
  use `?`
  use `?`
  use `?`
  struct Empty
  impl trait `Empty`
  body
  impl trait `Empty`
  impl trait `Empty` [slot 0]
  body
  body
  fn payload_size
  body
  impl trait `Empty` [slot 1]
  fn encode
  body
  impl trait `Empty` [slot 2]
  body
  fn decode_payload
  body
  fn decode_from_prechecked_head
  body
  struct Value
  impl trait `Value`
  body
  impl trait `Value`
  impl trait `Value` [slot 0]
  body
  body
  fn payload_size
  body
  impl trait `Value` [slot 1]
  fn encode
  body
  impl trait `Value` [slot 2]
  body
  fn decode_payload
  body
  fn decode_from_prechecked_head
  body
  struct Swap
  impl trait `#[event]` [slot 0]
  body
  fn emit
  body
trait header impl trait `#[abi]` [slot 0]
    edges:
      value payload_end -> fn payload_end
      value payload_end_with_input_len -> fn payload_end_with_input_len
      lex -> mod header-member-graphs
      Self -> impl trait `#[abi]` [slot 0]
    types: []
    consts: []
    methods: [payload_end, payload_end_with_input_len]
    children: ["fn payload_end", "fn payload_end_with_input_len"]
trait header impl trait `#[abi]` [slot 1]
    edges:
      value encode -> fn encode
      lex -> mod header-member-graphs
      Self -> impl trait `#[abi]` [slot 1]
    types: []
    consts: []
    methods: [encode]
    children: ["fn encode"]
trait header impl trait `#[abi]` [slot 2]
    edges:
      anon -> body
      value decode_payload -> fn decode_payload
      value decode_from_prechecked_head -> fn decode_from_prechecked_head
      lex -> mod header-member-graphs
      Self -> impl trait `#[abi]` [slot 2]
    types: []
    consts: [CHECKS_HEAD_FRAME]
    methods: [decode_payload, decode_from_prechecked_head]
    children: ["body", "fn decode_payload", "fn decode_from_prechecked_head"]
trait header impl trait `Empty` [slot 0]
    edges:
      anon -> body
      anon -> body
      value payload_size -> fn payload_size
      lex -> mod Requests
      Self -> impl trait `Empty` [slot 0]
    types: []
    consts: [HEAD_SIZE, IS_DYNAMIC]
    methods: [payload_size]
    children: ["body", "body", "fn payload_size"]
trait header impl trait `Empty` [slot 1]
    edges:
      value encode -> fn encode
      lex -> mod Requests
      Self -> impl trait `Empty` [slot 1]
    types: []
    consts: []
    methods: [encode]
    children: ["fn encode"]
trait header impl trait `Empty` [slot 2]
    edges:
      anon -> body
      value decode_payload -> fn decode_payload
      value decode_from_prechecked_head -> fn decode_from_prechecked_head
      lex -> mod Requests
      Self -> impl trait `Empty` [slot 2]
    types: []
    consts: [CHECKS_HEAD_FRAME]
    methods: [decode_payload, decode_from_prechecked_head]
    children: ["body", "fn decode_payload", "fn decode_from_prechecked_head"]
trait header impl trait `Value` [slot 0]
    edges:
      anon -> body
      anon -> body
      value payload_size -> fn payload_size
      lex -> mod Requests
      Self -> impl trait `Value` [slot 0]
    types: []
    consts: [HEAD_SIZE, IS_DYNAMIC]
    methods: [payload_size]
    children: ["body", "body", "fn payload_size"]
trait header impl trait `Value` [slot 1]
    edges:
      value encode -> fn encode
      lex -> mod Requests
      Self -> impl trait `Value` [slot 1]
    types: []
    consts: []
    methods: [encode]
    children: ["fn encode"]
trait header impl trait `Value` [slot 2]
    edges:
      anon -> body
      value decode_payload -> fn decode_payload
      value decode_from_prechecked_head -> fn decode_from_prechecked_head
      lex -> mod Requests
      Self -> impl trait `Value` [slot 2]
    types: []
    consts: [CHECKS_HEAD_FRAME]
    methods: [decode_payload, decode_from_prechecked_head]
    children: ["body", "fn decode_payload", "fn decode_from_prechecked_head"]
trait header impl trait `#[event]` [slot 0]
    edges:
      anon -> body
      value emit -> fn emit
      lex -> mod header-member-graphs
      Self -> impl trait `#[event]` [slot 0]
    types: []
    consts: [TOPIC0]
    methods: [emit]
    children: ["body", "fn emit"]
impl traits:
  impl trait `#[abi]`
  impl trait `#[abi]` [slot 0]
  impl trait `#[abi]` [slot 1]
  impl trait `#[abi]` [slot 2]
  impl trait `#[abi]`
  impl trait `#[abi]`
  impl trait `#[abi]`
  impl trait `Empty`
  impl trait `Empty`
  impl trait `Empty` [slot 0]
  impl trait `Empty` [slot 1]
  impl trait `Empty` [slot 2]
  impl trait `Value`
  impl trait `Value`
  impl trait `Value` [slot 0]
  impl trait `Value` [slot 1]
  impl trait `Value` [slot 2]
  impl trait `#[event]` [slot 0]
impls:
"####;

const EXPECTED_ERRORS: &str = r####"file:///tmp/header-member-graphs.fe 523..549 `impl Packet with (BadImpl)`
A member of an inherent header must be a function or a constant; the quotation at header-member-graphs.fe:7 writes an `impl`
file:///tmp/header-member-graphs.fe 523..551 `impl Other with (BadImplToo)`
A member of an inherent header must be a function or a constant; the quotation at header-member-graphs.fe:15 writes an `impl`
"####;

const EXPECTED_SPANS: &str = r####"tally: name header-member-graphs.fe 458..463 `tally`
tally: body header-member-graphs.fe 478..584 `{                 impl Inner for Target { const fn m(self) -> u256 { 2 } }                 1             }`
payload_bits: name header-member-graphs.fe 790..802 `payload_bits`
payload_bits: body header-member-graphs.fe 813..821 `{ ${k} }`
scaled: name header-member-graphs.fe 1004..1010 `scaled`
scaled: body header-member-graphs.fe 1021..1026 `{ 3 }`
widened: name header-member-graphs.fe 1283..1290 `widened`
widened: body header-member-graphs.fe 1301..1309 `{ ${k} }`
generated_count: name header-member-graphs.fe 454..469 `generated_count`
generated_count: body header-member-graphs.fe 480..495 `{ boost(${n}) }`
"####;

const EXPECTED_DEPENDENCY_SPANS: &str = r####"generated_count: name lib.fe 316..331 `generated_count`
generated_count: body lib.fe 342..357 `{ boost(${n}) }`
items: ["mod lib", "use `?`", "use `?`", "struct Pair", "impl `impl Pair with (lib::Make)`", "fn generated_count", "body", "fn run", "body"]
"####;

const EXPECTED_CALLABLE: &str = r####"impl trait `impl Fn(u256) -> u256 for Triple with (Calls)`: types [Out]
impl trait `impl FnMut(u256) -> u256 for Double with (CallsMut)`: types [Out]
--- open Out
impl trait `impl Fn(u256) -> _ for Triple with (Calls)`: types [Out]
impl trait `impl FnMut(u256) -> u256 for Double with (CallsMut)`: types [Out]
"####;

// ---- The module's graph holds no header members -----------------------------

fn is_derive_header(db: &DriverDataBase, item: ItemKind<'_>) -> bool {
    match item {
        ItemKind::ImplTrait(header) => {
            header.derive_provider(db).is_some() || header.short_form_derive_site(db).is_some()
        }
        ItemKind::Impl(header) => header.derive_provider(db).is_some(),
        _ => false,
    }
}

/// Every scope of the module's own graph with its edges and its publication
/// parent, in the graph's order.
fn render_module_graph(db: &DriverDataBase) -> String {
    let graph = module_of(db).scope_graph(db);
    let mut out = String::new();
    for (scope, data) in &graph.scopes {
        let publication = data
            .publication_parent
            .map_or("-".to_string(), |parent| scope_label(db, parent));
        out.push_str(&format!(
            "{} (published in {publication})\n",
            scope_label(db, *scope)
        ));
        for edge in &data.edges {
            out.push_str(&format!(
                "    {} -> {}\n",
                edge_label(db, edge.kind),
                scope_label(db, edge.dest)
            ));
        }
    }
    out
}

#[test]
fn module_graph_holds_no_header_members() {
    for source in [WRITTEN_HEADERS, SHORT_FORMS] {
        let db = prepared(source);
        let module = module_of(&db);
        let headers: Vec<ScopeId> = module
            .all_items(&db)
            .iter()
            .filter(|item| is_derive_header(&db, **item))
            .map(|item| item.scope())
            .collect();
        assert!(!headers.is_empty());
        for (scope, data) in &module.scope_graph(&db).scopes {
            if let Some(parent) = data.publication_parent {
                assert!(
                    !headers.contains(&parent),
                    "{} is published into the derive header {} within the module's graph",
                    scope_label(&db, *scope),
                    scope_label(&db, parent),
                );
            }
        }
        // The members are reached through the header all the same.
        let generated: usize = module
            .all_items(&db)
            .iter()
            .filter_map(|item| match item {
                ItemKind::ImplTrait(header) if is_derive_header(&db, *item) => {
                    Some(header.methods(&db).count())
                }
                ItemKind::Impl(header) if is_derive_header(&db, *item) => {
                    Some(header.funcs(&db).count())
                }
                _ => None,
            })
            .sum();
        assert!(generated > 0);
    }
}

#[test]
fn module_graph_ignores_header_plans() {
    use salsa::Setter;
    let mut db = prepared(WRITTEN_HEADERS);
    let header_text = "impl Facts for Target with (Writes)";
    let start = WRITTEN_HEADERS.find(header_text).unwrap();
    let range = parser::TextRange::at(
        u32::try_from(start).unwrap().into(),
        u32::try_from(header_text.len()).unwrap().into(),
    );
    let methods = |db: &DriverDataBase| -> Vec<String> {
        module_of(db)
            .all_impl_traits(db)
            .iter()
            .filter(|header| header.derive_provider(db).is_some())
            .filter(|header| describe(db, (**header).into()).contains("impl Facts for Target"))
            .flat_map(|header| header.methods(db).collect::<Vec<_>>())
            .filter_map(|func| func.name(db).to_opt().map(|name| name.data(db).to_string()))
            .collect()
    };
    let before_graph = render_module_graph(&db);
    // The whole value, ids and diagnostics included: `Debug` prints every field.
    let before_value = format!("{:?}", module_of(&db).scope_graph(&db));
    assert_eq!(methods(&db), ["tally"]);

    let inputs = db.generation_inputs();
    let requests = inputs.requests(&db).clone();
    let kept: Vec<_> = requests
        .iter()
        .filter(|request| request.request_impl != Some(range))
        .cloned()
        .collect();
    assert_eq!(kept.len() + 1, requests.len());
    inputs.set_requests(&mut db).to(kept);

    let after_graph = render_module_graph(&db);
    assert!(
        format!("{:?}", module_of(&db).scope_graph(&db)) == before_value,
        "the module's graph value changed when the plan of a header was removed"
    );
    assert!(
        after_graph == before_graph,
        "the module's graph changed when the plan of a header was removed"
    );
    assert_eq!(methods(&db), Vec::<String>::new());
}

// ---- Review controls: a module in a generated body, a record after its header ----

const MOD_IN_BODY: &str = r#"use core::derive::Derive
use core::meta::{Code, Item, Record}

trait Facts {
    fn tally(self) -> u256
}
struct Writes {}
impl Derive<trait Facts> for Writes {
    const fn derive(_ record: Record) -> Code<Item> {
        quote {
            fn tally(self) -> u256 {
                mod helper {
                    pub fn one() -> u256 { 1 }
                }
                helper::one()
            }
        }
    }
}
struct Target {}
impl Facts for Target with (Writes)
"#;

#[test]
fn a_mod_in_a_generated_body_keeps_its_edges() {
    let db = prepared(MOD_IN_BODY);
    let module = module_of(&db);
    let helper = module
        .all_mods(&db)
        .iter()
        .copied()
        .find(|m| {
            m.name(&db)
                .to_opt()
                .is_some_and(|name| name.data(&db) == "helper")
        })
        .expect("the generated module");
    let mut out = String::new();
    render_edges(&db, helper.scope(), &mut out);
    check(
        "a_mod_in_a_generated_body_keeps_its_edges",
        &out,
        EXPECTED_MOD_EDGES,
    );
}

const RECORD_HOLE: &str = r#"use core::derive::{Derive, DeriveInherent}
use core::meta::{Code, Item, Record}

trait Sealed {}
struct Seal {}
impl DeriveInherent for Seal {
    const fn derive(_ record: Record) -> Code<Item> {
        quote {
            pub fn carrier() -> u256 {
                impl Sealed for ${record} {}
                0
            }
        }
    }
}
"#;

fn outcome(source: &str) -> String {
    let (db, file) = input(source);
    match prepare_file(&db, file) {
        Ok(view) => format!("prepared: {}", view.is_some()),
        Err(error) => error.cause,
    }
}

#[test]
fn a_quoted_impl_names_only_the_records_lowered_before_its_header() {
    let after = format!("{RECORD_HOLE}impl X with (Seal)\nstruct X {{}}\n");
    let before = format!("{RECORD_HOLE}struct X {{}}\nimpl X with (Seal)\n");
    let out = format!(
        "record after the header: {}\nrecord before the header: {}\n",
        outcome(&after),
        outcome(&before)
    );
    check(
        "a_quoted_impl_names_only_the_records_lowered_before_its_header",
        &out,
        EXPECTED_RECORD_HOLE,
    );
}

const EXPECTED_MOD_EDGES: &str = r####"    edges:
      ingot -> mod header-member-graphs
      anon -> use `?`
      anon -> use `?`
      value one -> fn one
      super -> mod header-member-graphs
      self -> mod helper
"####;

const EXPECTED_RECORD_HOLE: &str = r####"record after the header: a header that generates an implementation for a reflected record must come after the record's declaration
record before the header: prepared: true
"####;
