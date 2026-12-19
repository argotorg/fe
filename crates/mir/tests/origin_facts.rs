use common::InputDb;
use driver::DriverDataBase;
use fe_mir::{
    RuntimeInstanceOwnerKey, RuntimePackage, build_runtime_package,
    runtime::stable_key::{body_owner_trace_identity, type_identity},
    trace::emit_mir_facts,
};
use hir::{
    analysis::ty::ty_check::BodyOwner,
    hir_def::{Func, TopLevelMod},
};
use std::collections::BTreeSet;
use trace_facts::{TraceFact, TraceValidator};
use url::Url;

fn find_func<'db>(db: &'db DriverDataBase, top_mod: TopLevelMod<'db>, name: &str) -> Func<'db> {
    top_mod
        .all_funcs(db)
        .iter()
        .copied()
        .find(|func| {
            func.name(db)
                .to_opt()
                .is_some_and(|ident| ident.data(db) == name)
        })
        .unwrap_or_else(|| panic!("missing function `{name}`"))
}

fn package_statement_and_terminator_count<'db>(
    db: &'db DriverDataBase,
    package: RuntimePackage<'db>,
) -> usize {
    package
        .functions(db)
        .iter()
        .map(|function| {
            function
                .instance(db)
                .body(db)
                .blocks
                .iter()
                .map(|block| block.stmts.len() + 1)
                .sum::<usize>()
        })
        .sum()
}

fn package_runtime_local_count<'db>(
    db: &'db DriverDataBase,
    package: RuntimePackage<'db>,
) -> usize {
    package
        .functions(db)
        .iter()
        .map(|function| function.instance(db).body(db).locals.len())
        .sum()
}

fn package_block_count<'db>(db: &'db DriverDataBase, package: RuntimePackage<'db>) -> usize {
    package
        .functions(db)
        .iter()
        .map(|function| function.instance(db).body(db).blocks.len())
        .sum()
}

fn origin_node_kind_count(facts: &[TraceFact], kind: &str) -> usize {
    facts
        .iter()
        .filter(|fact| matches!(fact, TraceFact::OriginNode(node) if node.key.kind() == kind))
        .count()
}

#[test]
fn mir_trace_emitter_covers_statements_and_terminators() {
    let mut db = DriverDataBase::default();
    let file_url = Url::parse("file:///runtime_trace_facts.fe").unwrap();
    let file = db.workspace().touch(
        &mut db,
        file_url,
        Some(
            r#"
pub fn main() -> u256 {
    let x: u256 = 1
    x
}
"#
            .to_string(),
        ),
    );
    let top_mod = db.top_mod(file);
    let _ = find_func(&db, top_mod, "main");
    let package = build_runtime_package(&db, top_mod).expect("runtime package should build");
    let facts = emit_mir_facts(&db, package);
    let summary = TraceValidator::validate(&facts).unwrap();

    for fact in &facts {
        if let trace_facts::TraceFact::OriginNode(node) = fact
            && node.key.kind().starts_with("runtime.")
        {
            assert!(node.key.owner_key().starts_with("runtime-instance:"));
        }
    }
    assert_eq!(
        origin_node_kind_count(&facts, "runtime.stmt")
            + origin_node_kind_count(&facts, "runtime.terminator"),
        package_statement_and_terminator_count(&db, package)
    );
    assert_eq!(
        origin_node_kind_count(&facts, "runtime.local"),
        package_runtime_local_count(&db, package)
    );
    assert_eq!(
        origin_node_kind_count(&facts, "runtime.block"),
        package_block_count(&db, package)
    );
    assert_eq!(
        origin_node_kind_count(&facts, "runtime.function"),
        package.functions(&db).len()
    );
    assert!(
        summary.edge_count > 0,
        "MIR trace should link runtime origins back to HIR origins"
    );
    assert!(
        facts.iter().any(|fact| matches!(
            fact,
            TraceFact::OriginEdge(edge)
                if matches!(edge.from.kind(), "runtime.stmt" | "runtime.terminator")
                    && matches!(edge.to.kind(), "hir.expr" | "hir.stmt")
                    && edge.label == trace_facts::OriginEdgeLabel::LoweredFrom
        )),
        "MIR trace should include runtime-to-HIR lowering edges"
    );
    assert!(
        facts
            .iter()
            .any(|fact| matches!(fact, TraceFact::DisplayName(display) if display.name == "x")),
        "MIR trace should preserve source-local display names for semantic locals"
    );
    assert!(
        facts
            .iter()
            .any(|fact| matches!(fact, TraceFact::CompilerEvent(event) if event.phase == trace_facts::CompilerPhase::Mir)),
        "MIR trace should include causal MIR compiler events"
    );
    assert!(
        facts
            .iter()
            .any(|fact| matches!(fact, TraceFact::Variable(variable) if variable.name == "x")),
        "MIR trace should include source-local variable facts for semantic locals"
    );
    assert!(
        facts
            .iter()
            .any(|fact| matches!(fact, TraceFact::Storage(_))),
        "MIR trace should include storage facts for runtime locals"
    );
}

#[test]
fn mir_trace_emits_cfg_and_natural_loop_facts() {
    let mut db = DriverDataBase::default();
    let file_url = Url::parse("file:///runtime_trace_loop_facts.fe").unwrap();
    let file = db.workspace().touch(
        &mut db,
        file_url,
        Some(
            r#"
pub fn main() -> u32 {
    var i: u32 = 0
    while i < 4 {
        i = i + 1
    }
    i
}
"#
            .to_string(),
        ),
    );
    let top_mod = db.top_mod(file);
    let _ = find_func(&db, top_mod, "main");
    let package = build_runtime_package(&db, top_mod).expect("runtime package should build");
    let facts = emit_mir_facts(&db, package);

    TraceValidator::validate(&facts).unwrap();
    assert!(
        facts.iter().any(|fact| matches!(fact, TraceFact::Block(_))),
        "MIR trace should emit target-neutral block facts"
    );
    assert!(
        facts
            .iter()
            .any(|fact| matches!(fact, TraceFact::CfgEdge(_))),
        "MIR trace should emit CFG edges from MIR terminators"
    );
    assert!(
        facts.iter().any(|fact| matches!(
            fact,
            TraceFact::Loop(loop_fact)
                if loop_fact.phase == trace_facts::CompilerPhase::Mir
        )),
        "MIR trace should derive natural loops from the MIR CFG"
    );
    assert!(
        facts.iter().any(|fact| matches!(
            fact,
            TraceFact::LoopBlock(block) if block.role == trace_facts::LoopBlockRole::Header
        )),
        "MIR loop facts should identify a header block"
    );
}

/// A module can monomorphize the same source function once per contract.
/// Those copies are distinct compiled functions but one source entity, so
/// their facts must be emitted once instead of colliding on the shared origin
/// owner key.
#[test]
fn repeated_monomorphizations_emit_one_fact_set() {
    let mut db = DriverDataBase::default();
    let file_url = Url::parse("file:///two_contracts.fe").unwrap();
    let file = db.workspace().touch(
        &mut db,
        file_url,
        Some(
            r#"
msg AMsg {
    #[selector = 0x01]
    Get {} -> u32,
}

struct AStore {}

pub contract A {
    store: AStore

    recv AMsg {
        Get {} -> u32 {
            return 1
        }
    }
}

msg BMsg {
    #[selector = 0x02]
    Get {} -> u32,
}

struct BStore {}

pub contract B {
    store: BStore

    recv BMsg {
        Get {} -> u32 {
            return 2
        }
    }
}
"#
            .to_string(),
        ),
    );
    let top_mod = db.top_mod(file);
    let package = build_runtime_package(&db, top_mod).expect("runtime package should build");
    let facts = emit_mir_facts(&db, package);

    // Both contracts instantiate the same std helpers; without dedup the
    // shared origin keys collide and validation fails.
    TraceValidator::validate(&facts).expect("repeated monomorphizations must not collide");

    let expected_owners = package
        .functions(&db)
        .iter()
        .map(|function| {
            RuntimeInstanceOwnerKey::for_instance(&db, function.instance(&db))
                .as_str()
                .to_string()
        })
        .collect::<std::collections::BTreeSet<_>>();
    let emitted_owners = facts
        .iter()
        .filter_map(|fact| match fact {
            TraceFact::Function(function) => Some(function.function.owner_key().to_string()),
            _ => None,
        })
        .collect::<std::collections::BTreeSet<_>>();
    assert_eq!(
        emitted_owners, expected_owners,
        "each stable runtime owner should contribute exactly one function fact"
    );
}

/// One HIR identity per body, no matter how many instantiations exist: both
/// runtime instances of a generic function must link their LoweredFrom edges
/// to the SAME hir.expr/hir.stmt owner, and that owner's facts are emitted
/// exactly once (a duplicate would be a DuplicateOriginNode validation error).
#[test]
fn generic_instantiations_share_one_hir_body_identity() {
    let mut db = DriverDataBase::default();
    let file_url = Url::parse("file:///hir_identity_generic.fe").unwrap();
    let file = db.workspace().touch(
        &mut db,
        file_url,
        Some(
            r#"
fn pick<T>(x: T) -> T {
    x
}

pub fn main() -> u256 {
    let a: u256 = pick(1)
    let b: u8 = pick(2)
    a
}
"#
            .to_string(),
        ),
    );
    let top_mod = db.top_mod(file);
    let package = build_runtime_package(&db, top_mod).expect("runtime package should build");
    let facts = emit_mir_facts(&db, package);
    TraceValidator::validate(&facts).expect("shared HIR identity must validate");

    let pick_instances = package
        .functions(&db)
        .iter()
        .filter(|function| function.symbol(&db).contains("pick"))
        .count();
    assert_eq!(pick_instances, 2, "expected two instantiations of `pick`");

    // Owners of HIR targets reached from runtime origins of `pick` instances.
    let mut pick_hir_owners = BTreeSet::new();
    for fact in &facts {
        if let TraceFact::OriginEdge(edge) = fact
            && matches!(edge.from.kind(), "runtime.stmt" | "runtime.terminator")
            && edge.from.owner_key().contains("pick")
            && matches!(edge.to.kind(), "hir.expr" | "hir.stmt")
        {
            pick_hir_owners.insert(edge.to.owner_key().to_string());
        }
    }
    assert_eq!(
        pick_hir_owners.len(),
        1,
        "both instantiations must share one HIR body owner, got {pick_hir_owners:?}"
    );
    let owner = pick_hir_owners.iter().next().unwrap();
    assert!(
        !owner.contains("subst"),
        "HIR body identity must be generics-free: {owner}"
    );
    assert!(
        !owner.contains("runtime-instance"),
        "HIR body identity must not embed the runtime instance: {owner}"
    );
}

/// Same-named methods in different impl blocks must mint DIFFERENT HIR body
/// identities, and the impl context must be spelled out textually (type name
/// visible) instead of compressed to a fingerprint.
#[test]
fn distinct_impl_bodies_mint_distinct_textual_hir_identities() {
    let mut db = DriverDataBase::default();
    let file_url = Url::parse("file:///hir_identity_impls.fe").unwrap();
    let file = db.workspace().touch(
        &mut db,
        file_url,
        Some(
            r#"
struct Foo {}

struct Bar {}

impl Foo {
    fn get(self) -> u256 {
        1
    }
}

impl Bar {
    fn get(self) -> u256 {
        2
    }
}

pub fn main() -> u256 {
    let foo: Foo = Foo {}
    let bar: Bar = Bar {}
    foo.get() + bar.get()
}
"#
            .to_string(),
        ),
    );
    let top_mod = db.top_mod(file);
    let package = build_runtime_package(&db, top_mod).expect("runtime package should build");
    let facts = emit_mir_facts(&db, package);
    TraceValidator::validate(&facts).expect("distinct impl identities must validate");

    let mut get_hir_owners = BTreeSet::new();
    for fact in &facts {
        if let TraceFact::OriginEdge(edge) = fact
            && matches!(edge.from.kind(), "runtime.stmt" | "runtime.terminator")
            && edge.from.owner_key().contains("get")
            && matches!(edge.to.kind(), "hir.expr" | "hir.stmt")
        {
            get_hir_owners.insert(edge.to.owner_key().to_string());
        }
    }
    assert_eq!(
        get_hir_owners.len(),
        2,
        "Foo::get and Bar::get must not share an HIR identity: {get_hir_owners:?}"
    );
    let owners = get_hir_owners.iter().cloned().collect::<Vec<_>>();
    assert!(
        owners.iter().any(|owner| owner.contains("Foo"))
            && owners.iter().any(|owner| owner.contains("Bar")),
        "impl context must be textual (type names visible), got {owners:?}"
    );
}

/// A `mut?` trait method implemented by one body per mode is two functions
/// of one name in one impl: each is its own HIR body.
#[test]
fn mode_bodies_mint_distinct_hir_identities() {
    let mut db = DriverDataBase::default();
    let file_url = Url::parse("file:///hir_identity_mode_bodies.fe").unwrap();
    let file = db.workspace().touch(
        &mut db,
        file_url,
        Some(
            r#"
trait Slot {
    fn slot(mut? self) -> mut? u256
}

struct Halved {
    word: u256,
}

impl Slot for Halved {
    fn slot(self) -> ref u256 {
        self.word / 2
    }

    fn slot(mut self) -> mut u256 {
        var value = self.word / 2
        yield mut value
        self.word = value * 2
    }
}
"#
            .to_string(),
        ),
    );
    let bodies = db
        .top_mod(file)
        .all_funcs(&db)
        .iter()
        .filter(|func| func.containing_impl_trait(&db).is_some())
        .map(|func| body_owner_trace_identity(&db, BodyOwner::Func(*func, None)))
        .collect::<Vec<_>>();
    assert_eq!(bodies.len(), 2, "expected both bodies of `slot`");
    assert_ne!(bodies[0], bodies[1], "one HIR identity for both bodies");
    assert!(
        bodies[1].strip_prefix(&bodies[0]) == Some("$mut"),
        "the `mut` body is the method at `mut`: {bodies:?}"
    );
}

#[test]
fn identities_of_differently_nested_trait_families_differ() {
    let mut db = DriverDataBase::default();
    let file_url = Url::parse("file:///nested_family_identity.fe").unwrap();
    let file = db.workspace().touch(
        &mut db,
        file_url,
        Some(
            r#"
trait Inner {
    type B
    type C
}
trait Outer {
    type A: * -> Constraint
    type C
}
struct Family<P: * -> Constraint> {}
type Split = Family<trait Outer<A = trait Inner<B = u8>, C = u16>>
type Nested = Family<trait Outer<A = trait Inner<B = u8, C = u16>>>
type SplitAgain = Family<trait Outer<C = u16, A = trait Inner<B = u8>>>
"#
            .to_string(),
        ),
    );
    let aliases = db.top_mod(file).all_type_aliases(&db);
    // Each alias lowers to a valid type, so that the identities below compare
    // three families and not three invalid types.
    for alias in aliases {
        assert!(!alias.ty(&db).has_invalid(&db));
    }
    let identity = |index: usize| type_identity(&db, aliases[index].ty(&db));
    assert_ne!(identity(0), identity(1));
    assert_eq!(identity(0), identity(2));
}
