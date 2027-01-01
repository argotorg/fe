use std::{fs, path::Path};

use common::{InputDb, generation::FrozenModulePlan};
use fe_driver::{DriverDataBase, init_ingot};
use hir::core::generation::{eval_module_request, file_generation_requests};
use url::Url;

const IMPLICIT: &str = "#![default_bounds(core::marker::Droppable)]";
const EXPLICIT: &str = "#![default_bounds()]";

// This is quoted by the provider and written out verbatim in the receiving ingot.
const TWINS: &str = r#"
pub fn relay<T>(_ value: own T) -> T { value }
pub fn lose<T>(_ unused: own T) {}

pub struct Duo<T: ?Droppable> { left: T, right: T }

pub fn from_pair<T>(_ pair: own (T, T)) -> Duo<T> {
    let (left, right) = pair
    Duo { left, right }
}

impl<T: ?Droppable> Duo<T> {
    pub fn into_pair(self: own Self) -> (T, T) {
        let Duo { left, right } = self
        (left, right)
    }
}

pub fn ordered_pair() -> bool {
    let duo = from_pair<u256>((11, 22))
    let constructed_in_order = duo.left == 11 && duo.right == 22
    let (left, right) = duo.into_pair()
    constructed_in_order && left == 11 && right == 22
}
"#;

const CALLS: &str = r#"
use ingot::{Payload, generated, written}

fn generated_relay(_ value: own Payload) -> Payload { generated::relay(value) }
fn written_relay(_ value: own Payload) -> Payload { written::relay(value) }
fn provider_relay(_ value: own Payload) -> Payload { provider::relay(value) }

fn generated_pair(_ pair: own (Payload, Payload)) -> (Payload, Payload) {
    let duo = generated::from_pair(pair)
    duo.into_pair()
}

fn written_pair(_ pair: own (Payload, Payload)) -> (Payload, Payload) {
    let duo = written::from_pair(pair)
    duo.into_pair()
}
"#;

const HOOK_CALL: &str = r#"
use ingot::Payload
fn require_hook<T: core::ops::Drop>(_ value: own T) -> T { value }
fn probe(_ value: own Payload) -> Payload { require_hook(value) }
"#;

fn write(root: &Path, name: &str, source: &str) {
    let path = root.join(name);
    fs::create_dir_all(path.parent().unwrap()).unwrap();
    fs::write(path, source).unwrap();
}

#[derive(Debug, PartialEq, Eq)]
struct Observation {
    expansion: FrozenModulePlan,
    loss: String,
    calls: String,
    hook: String,
}

fn observe(db: &DriverDataBase, host: &Url) -> Observation {
    let root = db
        .workspace()
        .get(db, &host.join("src/lib.fe").unwrap())
        .unwrap();
    let ingot = root.containing_ingot(db).unwrap();
    let requests = file_generation_requests(db, root);
    assert_eq!(requests.len(), 1);
    let expansion = eval_module_request(db, ingot, requests[0])
        .as_ref()
        .expect("generate the host module")
        .clone();
    let module = db.top_mod(root);
    let diagnostics = db.run_on_top_mod(module);
    assert!(diagnostics.is_empty(), "{}", diagnostics.format_diags(db));

    let check_calls = |name| {
        let file = db.workspace().get(db, &host.join(name).unwrap()).unwrap();
        let module = db.top_mod(file);
        let diagnostics = db.run_on_top_mod(module);
        if diagnostics.is_empty() {
            db.format_complete_diagnostics(&db.mir_diagnostics_for_top_mod(module))
        } else {
            diagnostics.format_diags(db)
        }
    };
    Observation {
        expansion,
        loss: db.format_complete_diagnostics(&db.mir_diagnostics_for_top_mod(module)),
        calls: check_calls("src/calls.fe"),
        hook: check_calls("src/hook_call.fe"),
    }
}

#[test]
fn generated_declarations_follow_the_receiving_ingots_defaults() {
    let tmp = tempfile::tempdir().unwrap();
    let root = tmp.path();
    write(
        root,
        "provider/fe.toml",
        "[ingot]\nname = \"provider\"\nversion = \"0.1.0\"\n",
    );
    write(
        root,
        "host/fe.toml",
        "[ingot]\nname = \"host\"\nversion = \"0.1.0\"\n\n[dependencies]\nprovider = { path = \"../provider\" }\n",
    );
    write(root, "host/src/calls.fe", CALLS);
    write(root, "host/src/hook_call.fe", HOOK_CALL);

    let base = Url::from_directory_path(root).unwrap();
    let host = base.join("host/").unwrap();
    let mut warm = DriverDataBase::default();
    // Every step edits one input. The handwritten declarations receive the same
    // source-bound edit as the quote so that they remain a control.
    for (index, (provider_default, host_default, field, explicit_relay, hook)) in [
        (IMPLICIT, EXPLICIT, "u256", false, false),
        (IMPLICIT, EXPLICIT, "Ticket", false, false),
        (IMPLICIT, EXPLICIT, "Ticket", true, false),
        (IMPLICIT, EXPLICIT, "Ticket", false, false),
        (EXPLICIT, EXPLICIT, "Ticket", false, false),
        (EXPLICIT, IMPLICIT, "Ticket", false, false),
        (EXPLICIT, IMPLICIT, "u256", false, false),
        (EXPLICIT, IMPLICIT, "u256", false, true),
    ]
    .into_iter()
    .enumerate()
    {
        let items = if explicit_relay {
            TWINS.replace("relay<T>", "relay<T: core::marker::Droppable>")
        } else {
            TWINS.to_owned()
        };
        let provider = format!(
            r#"{provider_default}
use core::meta::{{Code, Generate, Item}}
use core::reflect::Reflect

pub fn relay<T>(_ value: own T) -> T {{ value }}

pub struct MakeTwins {{}}
impl Generate for MakeTwins {{
    fn generate() -> Code<Item> uses (Reflect) {{
        quote {{ {items} }}
    }}
}}
"#,
        );
        let drop_impl = if hook {
            "impl core::ops::Drop for Payload { fn drop(own self) {} }"
        } else {
            ""
        };
        let recipient = format!(
            r#"{host_default}
pub carry struct Ticket {{}}
pub struct Payload {{ field: {field} }}
{drop_impl}

pub mod generated with (provider::MakeTwins)
pub mod written {{ {items} }}

static_assert(generated::relay<u256>(7) == 7)
static_assert(written::relay<u256>(7) == 7)
static_assert(generated::ordered_pair())
static_assert(written::ordered_pair())
"#,
        );
        for (path, source) in [
            ("provider/src/lib.fe", provider),
            ("host/src/lib.fe", recipient),
        ] {
            write(root, path, &source);
            if index != 0 {
                let url = base.join(path).unwrap();
                let file = warm.workspace().get(&warm, &url).unwrap();
                if file.text(&warm) != &source {
                    warm.workspace().update(&mut warm, url, source);
                }
            }
        }
        if index == 0 {
            assert!(!init_ingot(&mut warm, &host));
        }
        let mut fresh = DriverDataBase::default();
        assert!(!init_ingot(&mut fresh, &host));
        let actual = observe(&warm, &host);
        assert_eq!(actual, observe(&fresh, &host), "edit {index}");

        let implicit_host = host_default == IMPLICIT;
        let expected_losses = if implicit_host { 0 } else { 2 };
        assert_eq!(
            actual.loss.matches("error[").count(),
            expected_losses,
            "edit {index}\n{}",
            actual.loss
        );
        assert_eq!(
            actual.loss.matches("16-0020").count(),
            expected_losses,
            "edit {index}\n{}",
            actual.loss
        );

        let expected_call_errors = if field == "Ticket" {
            usize::from(provider_default == IMPLICIT)
                + 2 * usize::from(implicit_host || explicit_relay)
                + 2 * usize::from(implicit_host)
        } else {
            0
        };
        assert_eq!(
            actual.calls.matches("error[").count(),
            expected_call_errors,
            "edit {index}\n{}",
            actual.calls
        );
        assert_eq!(
            actual
                .calls
                .matches("doesn't implement `Droppable`")
                .count(),
            expected_call_errors,
            "edit {index}\n{}",
            actual.calls
        );

        if field == "u256" {
            if hook {
                assert!(actual.hook.is_empty(), "edit {index}\n{}", actual.hook);
            } else {
                assert!(
                    actual.hook.contains("doesn't implement `Drop`"),
                    "edit {index}\n{}",
                    actual.hook
                );
            }
        }
    }
}

#[test]
fn default_sets_follow_receiving_ingots_in_both_generation_forms() {
    const DEFINITIONS: &str = r#"
pub fn require_clear<T: ?core::marker::Droppable>() {}
pub fn require_drop<T: ?core::marker::Clearable>() {}
pub fn relay<T: ?core::marker::Droppable + ?core::marker::Clearable>(_ value: own T) -> T { value }
"#;
    // The carried type fails both marker predicates. Each call relaxes one
    // default, so a missing or leaked predicate changes a distinct error count.
    const PROBES: &str = r#"
use ingot::{Ticket, by_trait, by_expr, written}

fn check_clear() {
    by_trait::require_clear<Ticket>()
    by_expr::require_clear<Ticket>()
    written::require_clear<Ticket>()
}

fn check_drop() {
    by_trait::require_drop<Ticket>()
    by_expr::require_drop<Ticket>()
    written::require_drop<Ticket>()
}
"#;

    let tmp = tempfile::tempdir().unwrap();
    let root = tmp.path();
    write(
        root,
        "provider/fe.toml",
        "[ingot]\nname = \"provider\"\nversion = \"0.1.0\"\n",
    );
    write(
        root,
        "host/fe.toml",
        "[ingot]\nname = \"host\"\nversion = \"0.1.0\"\n\n[dependencies]\nprovider = { path = \"../provider\" }\n",
    );
    write(
        root,
        "provider/src/lib.fe",
        &format!(
            r#"{EXPLICIT}
use core::meta::{{Code, Generate, Item}}
use core::reflect::Reflect

pub fn relay<T>(_ value: own T) -> T {{ value }}

pub fn make() -> Code<Item> uses (Reflect) {{
    let target = "evm"
    quote {{
        #[cfg(target = ${{target}})]
        {DEFINITIONS}
    }}
}}

pub struct Factory {{}}
impl Generate for Factory {{
    fn generate() -> Code<Item> uses (Reflect) {{ make() }}
}}
"#,
        ),
    );
    write(root, "host/src/probes.fe", PROBES);

    let host = Url::from_directory_path(root)
        .unwrap()
        .join("host/")
        .unwrap();
    let host_source = host.join("src/lib.fe").unwrap();
    let probes = host.join("src/probes.fe").unwrap();
    let mut warm = DriverDataBase::default();
    let observe = |db: &DriverDataBase| {
        let file = db.workspace().get(db, &host_source).unwrap();
        let diags = db.run_on_top_mod(db.top_mod(file));
        assert!(diags.is_empty(), "{}", diags.format_diags(db));
        let file = db.workspace().get(db, &probes).unwrap();
        let module = db.top_mod(file);
        let diags = db.run_on_top_mod(module);
        if diags.is_empty() {
            db.format_complete_diagnostics(&db.mir_diagnostics_for_top_mod(module))
        } else {
            diags.format_diags(db)
        }
    };
    for (index, (entries, clear_errors, drop_errors)) in [
        ("core::marker::Droppable, core::marker::Clearable", 3, 3),
        ("core::marker::Clearable, core::marker::Droppable", 3, 3),
        ("core::marker::Clearable", 3, 0),
        ("", 0, 0),
        ("core::marker::Droppable", 0, 3),
    ]
    .into_iter()
    .enumerate()
    {
        let source = format!(
            r#"#![default_bounds({entries})]
pub carry struct Ticket {{}}

pub mod by_trait with (provider::Factory)
pub mod by_expr = provider::make()
pub mod written {{
    #[cfg(target = "evm")]
    {DEFINITIONS}
}}

fn transfer(_ value: own Ticket) -> Ticket {{
    provider::relay(written::relay(by_expr::relay(by_trait::relay(value))))
}}
"#,
        );
        write(root, "host/src/lib.fe", &source);
        if index == 0 {
            assert!(!init_ingot(&mut warm, &host));
        } else {
            warm.workspace()
                .update(&mut warm, host_source.clone(), source);
        }
        let mut fresh = DriverDataBase::default();
        assert!(!init_ingot(&mut fresh, &host));
        let actual = observe(&warm);
        assert_eq!(actual, observe(&fresh), "{entries}");
        assert_eq!(
            actual.matches("error[").count(),
            clear_errors + drop_errors,
            "{entries}\n{actual}"
        );
        assert_eq!(
            actual
                .matches("`Ticket` doesn't implement `Clearable`")
                .count(),
            clear_errors,
            "{entries}\n{actual}"
        );
        assert_eq!(
            actual
                .matches("`Ticket` doesn't implement `Droppable`")
                .count(),
            drop_errors,
            "{entries}\n{actual}"
        );
    }
}

#[test]
fn a_generated_module_cannot_set_the_default() {
    let source = r#"#![default_bounds(core::marker::Droppable)]
use core::meta::{Code, Generate, Item}
use core::reflect::Reflect

struct Generator {}
impl Generate for Generator {
    fn generate() -> Code<Item> uses (Reflect) {
        quote {
            pub mod nested {
                #![default_bounds()]
                pub const VALUE: u256 = 1
            }
        }
    }
}
mod generated with (Generator)
"#;
    let mut db = DriverDataBase::default();
    let url = Url::parse("file:///generated_default_header.fe").unwrap();
    let file = db.workspace().touch(&mut db, url, Some(source.to_owned()));
    let diagnostics = db.run_on_top_mod(db.top_mod(file)).finalize(&db);
    assert!(
        matches!(diagnostics.as_slice(), [d] if d.message.contains("unsupported `#![default_bounds]` attribute")),
        "{diagnostics:#?}"
    );
}

#[test]
fn expression_generated_modules_cannot_set_literal_or_spliced_defaults() {
    for (file_name, header) in [
        ("literal", "#![default_bounds()]"),
        (
            "spliced",
            "#![default_bounds(core::marker::Droppable = ${marker_value})]",
        ),
    ] {
        let binding = if file_name == "spliced" {
            "let marker_value: u256 = 1"
        } else {
            ""
        };
        let source = format!(
            r#"{IMPLICIT}
pub mod generated = {{
    {binding}
    quote {{
        pub mod nested {{
            {header}
            pub const VALUE: u256 = 1
        }}
    }}
}}
"#,
        );
        let mut db = DriverDataBase::default();
        let url = Url::parse(&format!("file:///generated_default_{file_name}.fe")).unwrap();
        let file = db.workspace().touch(&mut db, url, Some(source));
        let diagnostics = db.run_on_top_mod(db.top_mod(file)).finalize(&db);
        let placement = "unsupported `#![default_bounds]` attribute on module";
        let mut expected = vec![placement];
        if file_name == "spliced" {
            expected.insert(0, "expected `,` or `)` after a default bound path");
        }
        let messages: Vec<_> = diagnostics.iter().map(|d| d.message.as_str()).collect();
        assert_eq!(messages, expected, "{file_name}");
    }
}

#[test]
fn generated_decoders_and_logs_accept_the_traits_borrowed_parameters() {
    const TYPES: &str = r#"
use std::abi::sol

#[abi]
pub struct Pair { pub x: u32, pub y: u32 }

#[event]
pub struct Stored { pub x: u32 }

pub msg Updates {
    #[selector = sol("set(uint32)")]
    Set { x: u32 } -> u32,
}
"#;
    let tmp = tempfile::tempdir().unwrap();
    let root = tmp.path();
    write(
        root,
        "fe.toml",
        "[ingot]\nname = \"borrowed_parameters\"\nversion = \"0.1.0\"\n",
    );
    let mut db = DriverDataBase::default();
    let url = Url::from_directory_path(root).unwrap();
    let source = url.join("src/lib.fe").unwrap();
    write(root, "src/lib.fe", &format!("{EXPLICIT}\n{TYPES}"));
    assert!(!init_ingot(&mut db, &url));

    for header in [
        EXPLICIT,
        IMPLICIT,
        "#![default_bounds(core::marker::Droppable, core::marker::Clearable)]",
        EXPLICIT,
    ] {
        let file = db
            .workspace()
            .update(&mut db, source.clone(), format!("{header}\n{TYPES}"));
        let diags = db.run_on_ingot(file.containing_ingot(&db).unwrap());
        assert!(diags.is_empty(), "{header}\n{}", diags.format_diags(&db));
    }
}

#[test]
fn ownership_edits_refresh_diagnostics_and_runtime_cleanup() {
    use hir::analysis::ty::ty_check::BodyOwner;
    use mir::{RExpr, RStmt, build_ingot_module_runtime_package};

    let tmp = tempfile::tempdir().unwrap();
    let root = tmp.path();
    write(
        root,
        "fe.toml",
        "[ingot]\nname = \"ownership_edits\"\nversion = \"0.1.0\"\n",
    );
    let ingot_url = Url::from_directory_path(root).unwrap();
    let caller_url = ingot_url.join("src/lib.fe").unwrap();
    let model_url = ingot_url.join("src/model.fe").unwrap();
    let mut warm = DriverDataBase::default();
    let observe = |revision: &str, db: &DriverDataBase| {
        let file = db.workspace().get(db, &caller_url).unwrap();
        let ingot = file.containing_ingot(db).unwrap();
        let diagnostics = db.run_on_ingot(ingot);
        if !diagnostics.is_empty() {
            return (diagnostics.format_diags(db), None);
        }
        let diagnostics = db.format_complete_diagnostics(&db.mir_diagnostics_for_ingot(ingot));
        if !diagnostics.is_empty() {
            return (diagnostics, None);
        }

        let module = db.top_mod(file);
        let main = module.main_entry(db).unwrap();
        let package = build_ingot_module_runtime_package(db, module)
            .unwrap_or_else(|err| panic!("{revision}: {err:?}"))
            .expect("lower main");
        let main = package
            .functions(db)
            .iter()
            .map(|func| func.instance(db))
            .find(|instance| {
                instance.key(db).semantic(db).is_some_and(|semantic| {
                    matches!(semantic.key(db).owner(db), BodyOwner::Func(func, _) if func == main)
                })
            })
            .expect("find main in runtime package");
        let drop_calls = main
            .body(db)
            .blocks
            .iter()
            .flat_map(|block| &block.stmts)
            .filter(|stmt| {
                let RStmt::Assign {
                    expr: RExpr::Call { callee, .. },
                    ..
                } = stmt
                else {
                    return false;
                };
                callee.key(db).semantic(db).is_some_and(|semantic| {
                    matches!(semantic.key(db).owner(db), BodyOwner::Func(func, _)
                        if func.name(db).to_opt().is_some_and(|name| name.data(db) == "drop"))
                })
            })
            .count();
        (diagnostics, Some(drop_calls))
    };

    // The EVM can omit an empty destructor. Changing just its body to a
    // store must invalidate the caller's lowered cleanup as well.
    const STORE: &str = "impl core::ops::Drop for Payload { fn drop(own self) { unsafe { *self.output = self.field } } }";
    const EMPTY: &str = "impl core::ops::Drop for Payload { fn drop(own self) {} }";
    const LOSS: Option<&str> = Some("error[16-0020]");
    const MISSING_BOUND: Option<&str> = Some("doesn't implement `Droppable`");
    for (phase, (policy, header)) in [
        ("explicit defaults", EXPLICIT),
        ("implicit defaults", IMPLICIT),
        ("explicit defaults restored", EXPLICIT),
    ]
    .into_iter()
    .enumerate()
    {
        let caller = format!(
            r#"{header}
use ingot::model::{{make_payload, relay}}

pub fn main() {{
    let _payload = relay(make_payload())
}}
"#,
        );
        write(root, "src/lib.fe", &caller);
        if phase != 0 {
            warm.workspace()
                .update(&mut warm, caller_url.clone(), caller);
        }

        // A bare parameter already requires permission under the implicit header.
        let (relaxed, required) = if header == IMPLICIT {
            (": ?Droppable", "")
        } else {
            ("", ": core::marker::Droppable")
        };
        for (index, (revision, carried, bound, drop_impl, expected_error)) in [
            ("ordinary", false, "", "", None),
            ("carry", true, relaxed, "", LOSS),
            ("require permission", true, required, "", MISSING_BOUND),
            ("restore bound", true, relaxed, "", LOSS),
            ("restore field", false, "", "", None),
            ("empty hook", false, "", EMPTY, None),
            ("effectful hook", false, "", STORE, None),
            ("empty again", false, "", EMPTY, None),
            ("remove hook", false, "", "", None),
        ]
        .into_iter()
        .enumerate()
        {
            let revision = format!("{policy}, {revision}");
            let (field, value) = if carried {
                ("Ticket", "Ticket {}")
            } else {
                ("u256", "7")
            };
            let model = format!(
                r#"
pub carry struct Ticket {{}}
pub struct Payload {{ field: {field}, output: *u256 }}
{drop_impl}

pub fn make_payload() -> Payload {{
    Payload {{ field: {value}, output: core::ptr::alloc<u256>() }}
}}
pub fn relay<T{bound}>(_ value: own T) -> T {{ value }}
"#,
            );
            write(root, "src/model.fe", &model);
            // Each policy change keeps the model from the preceding phase's final step.
            if phase == 0 && index == 0 {
                assert!(!init_ingot(&mut warm, &ingot_url));
            } else if index != 0 {
                warm.workspace().update(&mut warm, model_url.clone(), model);
            }
            let mut cold = DriverDataBase::default();
            assert!(!init_ingot(&mut cold, &ingot_url));
            let actual = observe(&revision, &warm);
            assert_eq!(actual, observe(&revision, &cold), "{revision}");

            if let Some(expected) = expected_error {
                assert_eq!(
                    actual.0.matches("error[").count(),
                    1,
                    "{revision}\n{}",
                    actual.0
                );
                assert!(
                    actual.0.contains(expected) && actual.0.contains("`Payload`"),
                    "{revision}\n{}",
                    actual.0
                );
                assert_eq!(actual.1, None, "{revision}");
            } else {
                assert!(actual.0.is_empty(), "{revision}\n{}", actual.0);
                assert_eq!(
                    actual.1,
                    Some(usize::from(drop_impl == STORE)),
                    "{revision}"
                );
            }
        }
    }
}
