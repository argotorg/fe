//! The same database and compiler read both library configurations. Only
//! the bytes of the trusted Fe source file change between revisions.
use common::{
    InputDb,
    file::File,
    stdlib::{BuiltinLibrary, HasBuiltinCore, HasBuiltinStd, is_authorized_builtin_library},
};
use fe_hir::analysis::initialize_analysis_pass;
use fe_hir::analysis::semantic::{
    SemanticAccessAnalysisPass, SemanticInstance, drop_elaboration, identity_semantic_instance_key,
};
use fe_hir::analysis::ty::ty_check::BodyOwner;
use fe_hir::hir_def::ItemKind;
use fe_hir::semantic::constraints_for;
use fe_hir::test_db::{HirAnalysisTestDb, format_diagnostics};

const EMPTY: &str = "#![default_bounds()]";
const CLIENT: &str = "#![default_bounds(core::marker::Droppable)]";
const LIBRARY: &str = "#![default_bounds(ingot::marker::Droppable)]";
const CLIENT_BOTH: &str = "#![default_bounds(core::marker::Droppable, core::marker::Clearable)]";
const LIBRARY_BOTH: &str = "#![default_bounds(ingot::marker::Droppable, ingot::marker::Clearable)]";
const PRELUDE: &str = include_str!("../../../../ingots/core/src/prelude.fe");

const TICKET: &str = "pub carry struct Ticket {}";
const RELAY: &str = "
fn relay<T>(_ value: own T) -> T { value }
fn use_relay() -> Ticket { relay(Ticket {}) }
";

fn check(db: &HirAnalysisTestDb, file: File) -> String {
    let (module, _) = db.top_mod(file);
    let mut passes = initialize_analysis_pass();
    passes.add_module_pass("SemanticAccess", Box::new(SemanticAccessAnalysisPass));
    let diagnostics = passes.run_on_module(db, module);
    format_diagnostics(db, &diagnostics)
}

fn set_policy(db: &mut HirAnalysisTestDb, text: &str) {
    assert!(PRELUDE.starts_with(EMPTY));
    let url = db.builtin_core().base(db).join("src/prelude.fe").unwrap();
    db.workspace()
        .update(db, url, PRELUDE.replacen(EMPTY, text, 1));
    assert!(is_authorized_builtin_library(
        db,
        db.builtin_core(),
        BuiltinLibrary::Core
    ));
}

fn fresh(source: &str, policy: &str) -> String {
    let mut db = HirAnalysisTestDb::default();
    let file = db.new_stand_alone("defaults.fe".into(), source);
    set_policy(&mut db, policy);
    check(&db, file)
}

fn exercise(source: &str, under_empty: Option<&str>, under_default: Option<&str>) {
    let mut db = HirAnalysisTestDb::default();
    let file = db.new_stand_alone("defaults.fe".into(), source);
    for (header, expected) in [
        (EMPTY, under_empty),
        (LIBRARY, under_default),
        (EMPTY, under_empty),
    ] {
        set_policy(&mut db, header);
        let actual = check(&db, file);
        assert_eq!(
            actual,
            fresh(source, header),
            "after editing {header}\n{source}"
        );
        if let Some(reason) = expected {
            assert!(
                actual.contains(reason),
                "expected {reason} under {header}\n{source}\n{actual}"
            );
        } else {
            assert!(actual.is_empty(), "{header}\n{source}\n{actual}");
        }
    }
}

#[test]
fn the_prelude_changes_a_call_but_an_explicit_policy_wins() {
    let relay = format!("{TICKET}\n{RELAY}");
    exercise(&relay, None, Some("Droppable"));
    exercise(&format!("{EMPTY}\n{relay}"), None, None);
    exercise(
        &format!("{CLIENT}\n{relay}"),
        Some("Droppable"),
        Some("Droppable"),
    );
    exercise(
        &relay.replace("relay<T>", "relay<T: ?Droppable>"),
        None,
        None,
    );
}

#[test]
fn a_generic_loss_needs_evidence_even_without_a_call() {
    exercise(
        "fn silent<T>(_ value: own T) {}",
        Some("must be consumed"),
        None,
    );
    exercise("fn silent<T: Droppable>(_ value: own T) {}", None, None);
    exercise(
        "fn silent<T: ?Droppable + Copy>(_ value: own T) {}",
        None,
        None,
    );
    exercise(
        "fn silent<T>(_ value: own T) where T: ?Droppable {}",
        Some("must be consumed"),
        Some("must be consumed"),
    );
}

#[test]
fn trait_self_and_output_keep_their_defining_contracts() {
    let self_case = format!("{TICKET}\ntrait Accept {{}}\nimpl Accept for Ticket {{}}");
    exercise(&self_case, None, Some("Droppable"));
    exercise(
        &self_case.replace("trait Accept", "trait Accept where Self: ?Droppable"),
        None,
        None,
    );
    let output = format!(
        "{TICKET}\ntrait Source {{ type Out }}\nstruct X {{}}\nimpl Source for X {{ type Out = Ticket }}"
    );
    exercise(&output, None, Some("Droppable"));
    exercise(
        &output.replace("type Out }", "type Out: ?Droppable }"),
        None,
        None,
    );
    exercise(
        "trait Source { type Out }\nfn silent<S: Source>(_ x: own S::Out) {}",
        Some("must be consumed"),
        None,
    );
}

#[test]
fn bound_errors_name_the_declaration_and_the_selected_header() {
    fn sites(db: &HirAnalysisTestDb, file: File) -> Vec<String> {
        let (module, _) = db.top_mod(file);
        let diagnostics = initialize_analysis_pass().run_on_module(db, module);
        let [diag] = diagnostics.as_slice() else {
            panic!("{}", format_diagnostics(db, &diagnostics));
        };
        let diag = diag.to_complete(db);
        assert_eq!(diag.message, "trait bound is not satisfied");
        diag.sub_diagnostics
            .iter()
            .map(|label| {
                let span = label.span.as_ref().expect("each bound label has a source");
                span.file.text(db)[std::ops::Range::<usize>::from(span.range)].to_owned()
            })
            .collect()
    }

    let mut db = HirAnalysisTestDb::default();
    let source = format!(
        "{TICKET}\ntrait Source {{ type Out }}\nstruct X {{}}\nimpl Source for X {{ type Out = Ticket }}"
    );
    let output = db.new_stand_alone("output.fe".into(), &source);
    // Even when the outcome stays the same, the label follows the moved header.
    for prefix in ["", "// moved\n", ""] {
        set_policy(&mut db, &format!("{prefix}{LIBRARY}"));
        assert_eq!(
            sites(&db, output),
            ["Ticket", "Out", "ingot::marker::Droppable"]
        );
    }
    // An identical written bound takes precedence over the default.
    let written = db.new_stand_alone(
        "written.fe".into(),
        &format!("{CLIENT}\n{}", source.replace("Out }", "Out: Droppable }")),
    );
    assert_eq!(sites(&db, written), ["Ticket", "Droppable"]);
    let default = db.new_stand_alone(
        "default.fe".into(),
        &format!("{CLIENT}\n{TICKET}\ntrait Source {{ type Out = Ticket }}"),
    );
    assert_eq!(
        sites(&db, default),
        ["Ticket", "Out", "core::marker::Droppable"]
    );
    let call = db.new_stand_alone("call.fe".into(), &format!("{CLIENT}\n{TICKET}{RELAY}"));
    assert_eq!(sites(&db, call), ["relay", "T", "core::marker::Droppable"]);

    let clear = db.new_stand_alone(
        "clear.fe".into(),
        "use core::ptr::MemBuffer\ntrait Source { type Out = MemBuffer }",
    );
    for policy in [
        LIBRARY_BOTH,
        "\n#![default_bounds(\n    ingot::marker::Clearable, ingot::marker::Droppable\n)]",
        LIBRARY_BOTH,
    ] {
        set_policy(&mut db, policy);
        assert_eq!(
            sites(&db, clear),
            ["MemBuffer", "Out", "ingot::marker::Clearable"]
        );
    }
}

#[test]
fn invalid_relaxations_must_not_change_a_contract() {
    for case in [
        "fn bad<T: ?Copy>() {}",
        "fn bad<T: Droppable + ?Droppable>() {}",
        "fn bad<T: ?Droppable>() where T: Droppable {}",
        "fn bad<T>() where Option<T>: ?Droppable {}",
        "fn bad<F: * -> * + ?Droppable>() {}",
        "trait Bad { type Out: Droppable + ?Droppable }",
        "trait Bad: Droppable where Self: ?Droppable {}",
    ] {
        let report = fresh(case, EMPTY);
        assert!(report.contains("invalid default bound"), "{case}\n{report}");
    }
}

#[test]
fn reject_duplicate_malformed_and_nested_headers() {
    for case in [
        format!("{EMPTY}\n{EMPTY}\nstruct S {{}}"),
        "#![default_bounds(Other)]\ntrait Other {}".into(),
        "#![default_bounds(Alias)]\nuse core::marker::Droppable as Alias\nstruct Ordinary {}"
            .into(),
        "#![default_bounds(ingot::marker::Droppable)]\nmod marker { pub trait Droppable {} }"
            .into(),
        "#![default_bounds(core::marker::Copy)]\nstruct S {}".into(),
        "#![default_bounds(core::marker::Droppable = true)]\nstruct S {}".into(),
        "#![default_bounds(core::marker::Droppable<u32>)]\nstruct S {}".into(),
        "#![default_bounds(core::marker::Droppable, core::marker::Droppable)]\nstruct S {}".into(),
        "#[default_bounds()]\nstruct S {}".into(),
        format!("mod nested {{\n{EMPTY}\nstruct S {{}}\n}}"),
    ] {
        let report = fresh(&case, EMPTY);
        assert!(report.contains("default_bounds"), "{case}\n{report}");
    }
}

#[test]
fn a_header_needs_the_authored_builtin_marker_even_without_a_generic_item() {
    const MARKER: &str = include_str!("../../../../ingots/core/src/marker.fe");
    const ORIGINAL: &str = "pub trait Droppable {}";
    assert!(MARKER.contains(ORIGINAL));
    let mut db = HirAnalysisTestDb::default();
    // A matching path in the client cannot replace a missing builtin marker.
    let source = format!(
        "{CLIENT}\nmod core {{ pub mod marker {{ pub trait Droppable {{}} }} }}\nstruct Ordinary {{}}"
    );
    let file = db.new_stand_alone("marker_client.fe".into(), &source);
    let url = db.builtin_core().base(&db).join("src/marker.fe").unwrap();
    for replacement in [
        ORIGINAL,
        "pub trait Different {}",
        "pub trait Droppable<T> {}",
        "pub trait Droppable {}\npub trait Droppable {}",
        "pub trait Droppable { type Out }",
        "trait Droppable {}",
        ORIGINAL,
    ] {
        db.workspace().update(
            &mut db,
            url.clone(),
            MARKER.replacen(ORIGINAL, replacement, 1),
        );
        let report = check(&db, file);
        if replacement == ORIGINAL {
            assert!(report.is_empty(), "{report}");
        } else {
            assert!(
                report.contains("default_bounds") && report.contains("builtin core marker"),
                "{replacement}\n{report}"
            );
        }
    }
}

/// Re-exports keep the domain of the source item. A wrapper has its own
/// contract and must be checked even when no client calls it.
#[test]
fn reexport_and_forwarding_use_the_defining_ingot() {
    const CORE: &str = include_str!("../../../../ingots/core/src/lib.fe");
    const STD: &str = include_str!("../../../../ingots/std/src/lib.fe");
    const CORE_ADDITIONS: &str = "
pub fn ownership_relay<T>(_ x: own T) -> T { x }
pub fn need_permission<T: ingot::marker::Droppable>(_ x: own T) -> T { x }
";
    const STD_ADDITIONS: &str = "
pub use core::ownership_relay
pub fn local_identity<T>(_ x: own T) -> T { x }
pub fn forward<T>(_ x: own T) -> T { core::ownership_relay(x) }
";
    const CALLS: [&str; 4] = [
        "core::ownership_relay",
        "std::ownership_relay",
        "std::local_identity",
        "core::need_permission",
    ];

    fn clients(db: &mut HirAnalysisTestDb) -> [File; 4] {
        std::array::from_fn(|i| {
            db.new_stand_alone(
                format!("call{i}.fe").into(),
                &format!(
                    "{EMPTY}\n{TICKET}\nfn run() -> Ticket {{ {}(Ticket {{}}) }}",
                    CALLS[i]
                ),
            )
        })
    }

    fn observe(db: &mut HirAnalysisTestDb, files: [File; 4], core: &str, std: &str) -> [String; 6] {
        let core_url = db.builtin_core().base(db).join("src/lib.fe").unwrap();
        let std_url = db.builtin_std().base(db).join("src/lib.fe").unwrap();
        let core =
            db.workspace()
                .update(db, core_url, CORE.replacen(EMPTY, core, 1) + CORE_ADDITIONS);
        let std = db
            .workspace()
            .update(db, std_url, STD.replacen(EMPTY, std, 1) + STD_ADDITIONS);
        assert!(is_authorized_builtin_library(
            db,
            db.builtin_core(),
            BuiltinLibrary::Core
        ));
        assert!(is_authorized_builtin_library(
            db,
            db.builtin_std(),
            BuiltinLibrary::Std
        ));
        let [direct, reexport, identity, explicit] = files;
        [direct, reexport, identity, explicit, std, core].map(|file| check(db, file))
    }

    let mut warm = HirAnalysisTestDb::default();
    let files = clients(&mut warm);
    let cycle = [
        (LIBRARY, CLIENT),
        (LIBRARY, EMPTY),
        (EMPTY, EMPTY),
        (EMPTY, CLIENT),
        (LIBRARY, CLIENT),
    ];
    for &(core, std) in cycle.iter().chain(cycle.iter().rev().skip(1)) {
        let actual = observe(&mut warm, files, core, std);
        let mut cold = HirAnalysisTestDb::default();
        let cold_files = clients(&mut cold);
        assert_eq!(
            actual,
            observe(&mut cold, cold_files, core, std),
            "warm results differ for {core} {std}"
        );
        let core_limited = core == LIBRARY;
        let std_limited = std == CLIENT;
        let rejected = [
            core_limited,
            core_limited,
            std_limited,
            true,
            core_limited && !std_limited,
            false,
        ];
        for (i, (diagnostics, reject)) in actual.iter().zip(rejected).enumerate() {
            let name =
                CALLS
                    .get(i)
                    .copied()
                    .unwrap_or(if i == 4 { "std forward" } else { "core root" });
            if reject {
                let ty = if i == 4 { "T" } else { "Ticket" };
                assert!(
                    diagnostics.contains(&format!("`{ty}` doesn't implement `Droppable`")),
                    "{core} {std} {name}\n{diagnostics}"
                );
            } else {
                assert!(diagnostics.is_empty(), "{core} {std} {name}\n{diagnostics}");
            }
        }
    }
}

#[test]
fn associated_type_defaults_must_satisfy_explicit_bounds_before_use() {
    let bad = format!("{TICKET}\ntrait Source {{\n    type Out: Droppable = Ticket\n}}");
    // There is no impl or projection to trigger a use-site check.
    let missing_permission = "`Ticket` doesn't implement `Droppable`";
    exercise(&bad, Some(missing_permission), Some(missing_permission));

    let good = bad.replace("= Ticket", "= u256");
    exercise(
        &format!("{good}\nstruct Provider {{}}\nimpl Source for Provider {{}}"),
        None,
        None,
    );
}

#[test]
fn non_proper_generic_parameters_do_not_receive_disposal_defaults() {
    let source = format!(
        r#"
{TICKET}
struct Family<T: ?Droppable> {{ value: T }}
struct Provider {{}}

trait Accept<kind K, X: (K), F: * -> *, shape A, const N: usize> {{}}
impl Accept<Ticket, Family, (own Ticket,), 1> for Provider {{}}

fn forward<F>(_ value: own F<u8>) -> F<u8> where F: * -> * {{ value }}
fn use_family() -> Family<u8> {{ forward<Family>(Family {{ value: 7 }}) }}
"#
    );
    exercise(&source, None, None);

    // The same argument must be rejected when the declared kind of X is *.
    let proper = source.replace("kind K, X: (K)", "X");
    exercise(
        &proper,
        None,
        Some("`Ticket` doesn't implement `Droppable`"),
    );

    let constructor_opt_out = "fn bad<F: * -> * + ?Droppable>() {}";
    let invalid_opt_out = "a default can only be relaxed on a proper type parameter declared here";
    exercise(
        constructor_opt_out,
        Some(invalid_opt_out),
        Some(invalid_opt_out),
    );
}

#[test]
fn effect_provider_parameters_do_not_receive_disposal_defaults() {
    exercise(
        r#"
carry struct Key { value: u256 }

fn read_key() -> u256 uses (key: Key) { key.value }

fn read(_ key: Key) -> u256 {
    with (Key = key) { read_key() }
}
"#,
        None,
        None,
    );
}

#[test]
fn marker_sets_follow_binders_independently_of_header_order() {
    const REORDERED: &str = "#![default_bounds(core::marker::Clearable, core::marker::Droppable)]";
    let predicates = |header| {
        let mut db = HirAnalysisTestDb::default();
        let source = format!(
            r#"{header}
use core::marker::Clearable as Zeroable

fn both<T>(_ x: own T) -> T {{ x }}
fn keep_clear<T: ?Droppable>(_ x: own T) -> T {{ x }}
fn keep_drop<T>(_ x: own T) -> T where T: ?Zeroable {{ x }}
fn neither<T: ?Droppable + ?Zeroable>(_ x: own T) -> T {{ x }}
fn written_copy<T: ?Droppable + Copy>(_ x: own T) -> T where T: ?Zeroable {{ x }}
fn separate<T: ?Droppable, U: ?Zeroable>() {{}}
"#
        );
        let file = db.new_stand_alone("markers.fe".into(), &source);
        let report = check(&db, file);
        assert!(report.is_empty(), "{source}\n{report}");
        let (module, _) = db.top_mod(file);
        let mut predicates: Vec<_> = module
            .all_funcs(&db)
            .iter()
            .map(|&func| {
                let mut bounds: Vec<_> = constraints_for(&db, ItemKind::Func(func))
                    .list(&db)
                    .iter()
                    .map(|bound| {
                        let trait_name = bound.def(&db).name(&db).to_opt().unwrap().data(&db);
                        format!("{}: {trait_name}", bound.self_ty(&db).pretty_print(&db))
                    })
                    .collect();
                bounds.sort();
                (
                    func.name(&db).to_opt().unwrap().data(&db).to_string(),
                    bounds,
                )
            })
            .collect();
        predicates.sort();
        predicates
    };

    let both = predicates(CLIENT_BOTH);
    assert_eq!(both, predicates(REORDERED));
    let inspect = |set: &[(String, Vec<String>)], name: &str, expected: &[&str]| {
        let (_, actual) = set.iter().find(|(func, _)| func == name).unwrap();
        assert_eq!(actual.as_slice(), expected, "{name}");
    };
    inspect(&both, "both", &["T: Clearable", "T: Droppable"]);
    inspect(&both, "keep_clear", &["T: Clearable"]);
    inspect(&both, "keep_drop", &["T: Droppable"]);
    inspect(&both, "neither", &[]);
    inspect(&both, "written_copy", &["T: Copy"]);
    inspect(&both, "separate", &["T: Clearable", "U: Droppable"]);
    inspect(&predicates(CLIENT), "keep_drop", &["T: Droppable"]);
    inspect(&predicates(EMPTY), "keep_drop", &[]);
}

#[test]
fn each_marker_self_is_exempt_from_all_defaults() {
    const CORE: &str = include_str!("../../../../ingots/core/src/lib.fe");
    const MARKER: &str = include_str!("../../../../ingots/core/src/marker.fe");
    let mut db = HirAnalysisTestDb::default();
    let base = db.builtin_core().base(&db).clone();
    let marker = db.workspace().update(
        &mut db,
        base.join("src/marker.fe").unwrap(),
        format!("{MARKER}\npub trait Extra {{}}\npub trait Ordinary {{ fn value(self) -> u8 }}\n"),
    );
    db.workspace().update(
        &mut db,
        base.join("src/lib.fe").unwrap(),
        CORE.replacen(EMPTY, LIBRARY_BOTH, 1),
    );
    let (module, _) = db.top_mod(marker);
    let traits = module.all_traits(&db);
    for (name, expected) in [
        ("Clearable", &["Clearable"][..]),
        ("Droppable", &["Droppable"][..]),
        ("Extra", &["Extra"][..]),
        ("Ordinary", &["Clearable", "Droppable", "Ordinary"][..]),
    ] {
        let trait_ = traits
            .iter()
            .copied()
            .find(|trait_| trait_.name(&db).to_opt().unwrap().data(&db) == name)
            .unwrap();
        let mut bounds: Vec<_> = constraints_for(&db, ItemKind::Trait(trait_))
            .list(&db)
            .iter()
            .map(|bound| {
                bound
                    .def(&db)
                    .name(&db)
                    .to_opt()
                    .unwrap()
                    .data(&db)
                    .as_str()
            })
            .collect();
        bounds.sort();
        assert_eq!(bounds.as_slice(), expected, "{name}");
    }

    let client = db.new_stand_alone(
        "extra.fe".into(),
        "#![default_bounds(core::marker::Extra)]\nfn relay<T>(_ x: own T) -> T { x }\nfn run() -> u8 { relay(1) }",
    );
    let report = check(&db, client);
    assert!(
        report.contains("`u8` doesn't implement `Extra`"),
        "{report}"
    );
}

#[test]
fn each_marker_can_be_relaxed_on_self_and_associated_outputs() {
    let source = format!(
        r#"{CLIENT_BOTH}
{TICKET}
use core::ptr::MemBuffer
use core::marker::Clearable

trait Accept where Self: ?Droppable + ?Clearable {{}}
impl Accept for Ticket {{}}

trait Source {{ type Out: ?Clearable }}
impl Source for u8 {{ type Out = MemBuffer }}
"#
    );
    let report = fresh(&source, EMPTY);
    assert!(report.is_empty(), "{source}\n{report}");
    for (relaxation, missing) in [
        (
            "Self: ?Droppable + ?Clearable",
            "`Ticket` doesn't implement `Clearable`",
        ),
        (
            "Out: ?Clearable",
            "`MemBuffer` doesn't implement `Clearable`",
        ),
    ] {
        let retained = if relaxation.starts_with("Self") {
            "Self: ?Droppable"
        } else {
            "Out"
        };
        let source = source.replace(relaxation, retained);
        let report = fresh(&source, EMPTY);
        assert!(report.contains(missing), "{source}\n{report}");
    }
}

#[test]
fn relaxed_marker_identities_cannot_change_other_contracts() {
    for case in [
        "fn bad<T: ?Copy>() {}",
        "fn bad<T: ?Snapshot>() {}",
        "use core::marker::Clearable\nfn bad<T: ?Clearable>() where T: Clearable {}",
        "use core::marker::Clearable\nfn bad<T: Clearable>() where T: ?Clearable {}",
        "fn bad<T>() where Option<T>: ?Clearable {}",
        "trait Parent<T> { fn bad(self) where T: ?Clearable }",
        "trait Source { type Out }\nfn bad<T: Source>() where T::Out: ?Clearable {}",
        "mod other { pub trait Clearable {} }\nuse other::Clearable\nfn bad<T: ?Clearable>() {}",
    ] {
        let source = format!("{CLIENT_BOTH}\n{case}");
        let report = fresh(&source, EMPTY);
        assert!(
            report.contains("invalid default bound"),
            "{source}\n{report}"
        );
    }
}

#[test]
fn all_header_entries_need_distinct_eligible_marker_identities() {
    for path in [
        "core::marker::Clearable, core::marker::Clearable",
        "core::marker::Clearable<u8>",
        "core::marker::Clearable, core::marker::Copy",
        "core::marker::Clearable, core::marker::Snapshot",
        "core::marker::Clearable, core::marker::Pinned",
        "Alias",
        "other::Clearable",
    ] {
        let source = format!(
            "#![default_bounds({path})]\nuse core::marker::Clearable as Alias\nmod other {{ pub trait Clearable {{}} }}"
        );
        let report = fresh(&source, LIBRARY_BOTH);
        assert!(report.contains("default_bounds"), "{source}\n{report}");
    }
}

#[test]
fn an_eligible_name_must_still_be_an_authored_marker_declaration() {
    const MARKER: &str = include_str!("../../../../ingots/core/src/marker.fe");
    const ORIGINAL: &str = "pub trait Clearable {}";
    assert!(MARKER.contains(ORIGINAL));
    let mut db = HirAnalysisTestDb::default();
    let client = db.new_stand_alone("clearable.fe".into(), CLIENT_BOTH);
    let url = db.builtin_core().base(&db).join("src/marker.fe").unwrap();
    for declaration in [
        ORIGINAL,
        "pub trait Other {}",
        "trait Clearable {}",
        "pub unsafe trait Clearable {}",
        "pub trait Clearable<T> {}",
        "pub trait Clearable: Droppable {}",
        "pub trait Clearable where Self: Droppable {}",
        "pub trait Clearable { type Out }",
        "pub trait Clearable { fn clear(self) }",
        ORIGINAL,
    ] {
        db.workspace().update(
            &mut db,
            url.clone(),
            MARKER.replacen(ORIGINAL, declaration, 1),
        );
        let report = check(&db, client);
        if declaration == ORIGINAL {
            assert!(report.is_empty(), "{report}");
        } else {
            assert!(report.contains("default_bounds"), "{declaration}\n{report}");
        }
    }
}

#[test]
fn relaxing_one_marker_keeps_the_other_requirement_at_calls() {
    for (relaxation, expected) in [
        ("", &["Droppable", "Clearable"][..]),
        (": ?Droppable", &["Clearable"][..]),
        (": ?Clearable", &["Droppable"][..]),
        (": ?Droppable + ?Clearable", &[][..]),
    ] {
        let source = format!(
            r#"{TICKET}
use core::marker::Clearable
fn relay<T{relaxation}>(_ value: own T) -> T {{ value }}
fn use_relay() -> Ticket {{ relay(Ticket {{}}) }}
"#
        );
        let report = fresh(&source, LIBRARY_BOTH);
        for marker in ["Droppable", "Clearable"] {
            assert_eq!(
                report.contains(&format!("`Ticket` doesn't implement `{marker}`")),
                expected.contains(&marker),
                "{source}\n{report}"
            );
        }
        assert_eq!(
            report.matches("error[").count(),
            expected.len(),
            "{source}\n{report}"
        );
    }
}

#[test]
fn memory_owners_keep_destructor_obligations_until_transferred() {
    for header in [EMPTY, CLIENT_BOTH] {
        let mut db = HirAnalysisTestDb::default();
        let source = format!(
            r#"{header}
use core::ptr::{{Box, MemBuffer, MemVec}}

fn lose_box(_ value: own Box<u8>) {{}}
fn lose_vec(_ value: own MemVec<u8>) {{}}
fn lose_buffer(_ value: own MemBuffer) {{}}
fn transfer_box(_ value: own Box<u8>) -> Box<u8> {{ value }}
fn transfer_vec(_ value: own MemVec<u8>) -> MemVec<u8> {{ value }}
fn transfer_buffer(_ value: own MemBuffer) -> MemBuffer {{ value }}
"#
        );
        let file = db.new_stand_alone("memory_owners.fe".into(), &source);
        let report = check(&db, file);
        assert!(report.is_empty(), "{source}\n{report}");
        let (module, _) = db.top_mod(file);
        let funcs = module.all_funcs(&db);
        assert_eq!(funcs.len(), 6);
        for &func in funcs {
            let name = func.name(&db).to_opt().unwrap().data(&db);
            let key = identity_semantic_instance_key(&db, BodyOwner::Func(func, None));
            let instance = SemanticInstance::new(&db, key);
            let drops = drop_elaboration(&db, instance).expect("a checked body");
            let parts: Vec<_> = drops.drops.iter().flat_map(|(_, parts)| parts).collect();
            if name.starts_with("lose_") {
                let [part] = parts.as_slice() else {
                    panic!("{header} {name} should destroy one whole owner: {parts:?}");
                };
                assert!(
                    part.path.is_empty() && part.flags.is_empty(),
                    "{header} {name}"
                );
            } else {
                assert!(
                    parts.is_empty(),
                    "{header} {name} transfers the owner: {parts:?}"
                );
            }
        }
    }
}

#[test]
fn memory_owners_stay_move_only_under_either_header() {
    for header in [EMPTY, CLIENT_BOTH] {
        for ty in ["Box<u8>", "MemVec<u8>", "MemBuffer"] {
            let source = format!(
                r#"{header}
use core::ptr::{{Box, MemBuffer, MemVec}}
fn duplicate(_ value: own {ty}) -> ({ty}, {ty}) {{ (value, value) }}
"#
            );
            let report = fresh(&source, EMPTY);
            assert!(
                report.contains("error[16-0002]")
                    && report.contains("cannot use a value after it was moved")
                    && report.contains("(value, value)"),
                "{source}\n{report}"
            );

            let source = format!(
                r#"{header}
use core::ptr::{{Box, MemBuffer, MemVec}}
fn require_copy<T: Copy + ?core::marker::Clearable>(_ value: T) {{}}
fn check_copy(_ value: {ty}) {{ require_copy(value) }}
"#
            );
            let report = fresh(&source, EMPTY);
            assert!(
                report.contains(&format!("`{ty}` doesn't implement `Copy`")),
                "{source}\n{report}"
            );
        }
    }
}

#[test]
fn own_where_subjects_follow_the_same_binder_as_plain_paths() {
    for mode in ["", "own "] {
        let prefix = format!("{CLIENT_BOTH}\nuse core::marker::Clearable\n");
        let source = format!(
            r#"{prefix}
{TICKET}
trait Accept where {mode}Self: ?Droppable + ?Clearable {{}}
impl Accept for Ticket {{}}
fn relay<T>(_ x: own T) -> T where {mode}T: ?Droppable + ?Clearable {{ x }}
fn forward(_ x: own Ticket) -> Ticket {{ relay(x) }}
"#
        );
        let report = fresh(&source, EMPTY);
        assert!(report.is_empty(), "{source}\n{report}");
        for case in [
            format!("fn bad<T: ?Droppable>() where {mode}T: Droppable {{}}"),
            format!("fn bad<T: Clearable>() where {mode}T: ?Clearable {{}}"),
            format!("trait Parent<T> {{ fn bad(self) where {mode}T: ?Droppable }}"),
            format!("trait Parent {{ fn bad<T: ?Clearable>(self) where {mode}T: Clearable }}"),
            format!("trait Bad: Droppable where {mode}Self: ?Droppable {{}}"),
            format!("fn bad<T>() where {mode}Option<T>: ?Droppable {{}}"),
        ] {
            let report = fresh(&format!("{prefix}{case}"), EMPTY);
            assert!(report.contains("invalid default bound"), "{case}\n{report}");
        }
    }
}

#[test]
fn header_diagnostics_preserve_attribute_style() {
    for (source, expected) in [
        (
            "#![default_bounds()]\n#![default_bounds()]\nstruct S {}",
            "duplicate `#![default_bounds]`",
        ),
        (
            "#![default_bounds(Other)]\ntrait Other {}",
            "invalid `#![default_bounds]`",
        ),
        (
            "#[default_bounds()]\nstruct S {}",
            "unsupported `#[default_bounds]`",
        ),
    ] {
        let report = fresh(source, EMPTY);
        assert!(report.contains(expected), "{source}\n{report}");
    }
}
