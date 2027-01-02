//! Constructor reflection, quotation and derive provider selection.

use std::collections::BTreeSet;

use common::{
    InputDb,
    diagnostics::{CompleteDiagnostic, Severity},
    generation::RequestKind,
    stdlib::is_embedded_builtin,
};
use fe_driver::DriverDataBase;
use hir::{
    analysis::diagnostics::DiagnosticVoucher,
    core::generation::{RequestSlot, eval_derive_body, ingot_generation_diagnostics},
};
use url::Url;

fn check_single_file(name: &str, src: &str) -> (bool, String) {
    let (errors, formatted, _) = file_diagnostics(name, src);
    (errors, formatted)
}

fn file_diagnostics(name: &str, src: &str) -> (bool, String, Vec<CompleteDiagnostic>) {
    let mut db = DriverDataBase::default();
    let url = Url::parse(&format!("file:///{name}.fe")).expect("valid file url");
    let file = db.workspace().touch(&mut db, url, Some(src.to_string()));
    let top_mod = db.top_mod(file);
    let mut diags: Vec<CompleteDiagnostic> = Vec::new();
    if let Some(ingot) = file.containing_ingot(&db) {
        diags.extend(
            ingot_generation_diagnostics(&db, ingot)
                .iter()
                .map(|d| d.to_complete(&db)),
        );
    }
    let hir_diags = db.run_on_top_mod(top_mod);
    let mut has_errors = !diags.is_empty() || hir_diags.has_errors(&db);
    if !has_errors {
        diags.extend(db.mir_diagnostics_for_top_mod(top_mod));
        has_errors = diags.iter().any(|d| d.severity == Severity::Error);
    }
    diags.extend(hir_diags.finalize(&db));
    (has_errors, db.format_complete_diagnostics(&diags), diags)
}

fn assert_ok(name: &str, src: &str) {
    let (has_errors, formatted) = check_single_file(name, src);
    assert!(
        !has_errors,
        "expected `{name}` to succeed, got:\n{formatted}"
    );
}

fn assert_err_contains(name: &str, src: &str, needle: &str) {
    let (has_errors, formatted, diagnostics) = file_diagnostics(name, src);
    assert!(
        has_errors,
        "expected `{name}` to fail with `{needle}`, but it succeeded"
    );
    assert!(
        diagnostics.iter().any(|d| d.severity == Severity::Error
            && (d.error_code.to_string().contains(needle)
                || d.message.contains(needle)
                || d.sub_diagnostics
                    .iter()
                    .any(|label| label.message.contains(needle))
                || d.notes.iter().any(|note| note.contains(needle)))),
        "expected `{name}` diagnostics to contain `{needle}`, got:\n{formatted}"
    );
}

fn ingot_gen_diags(db: &DriverDataBase, root_url: &Url) -> Vec<CompleteDiagnostic> {
    fn collect(
        db: &DriverDataBase,
        url: &Url,
        seen: &mut BTreeSet<String>,
        out: &mut Vec<CompleteDiagnostic>,
    ) {
        if is_embedded_builtin(url) || !seen.insert(url.as_str().to_string()) {
            return;
        }
        for (_, dep_url) in db.dependency_graph().direct_dependencies(db, url) {
            collect(db, &dep_url, seen, out);
        }
        if let Some(ingot) = db.workspace().containing_ingot(db, url.clone()) {
            out.extend(
                ingot_generation_diagnostics(db, ingot)
                    .iter()
                    .map(|d| d.to_complete(db)),
            );
        }
    }
    let mut seen = BTreeSet::new();
    let mut out = Vec::new();
    collect(db, root_url, &mut seen, &mut out);
    out
}

#[test]
fn kind_twin_12_ordinary_param_named_kind_and_star_derive_unchanged() {
    let src = r#"
use core::derive::Derive
use core::meta::{Code, Item}
use core::reflect::Reflect

struct Boxed<kind> {
    pub val: kind,
}

fn id<kind>(_ x: own kind) -> kind {
    x
}

pub trait Tag {
    fn tag() -> u256
}

pub struct TagProv {}

impl Derive<trait Tag> for TagProv {
    fn derive(_ subject: Type) -> Code<Item> uses (Reflect) {
        let _ = subject
        quote {
            fn tag() -> u256 { 33 }
        }
    }
}

pub struct ItemA {
    pub x: u256,
}

impl Tag for ItemA with (TagProv)

static_assert(ItemA::tag() == 33)
static_assert(id(Boxed { val: 5 }).val == 5)
"#;
    assert_ok("twin12_ordinary_kind_and_star_derive", src);
}

#[test]
fn unary_constructor_reflection_and_paired_oracle() {
    let src = r#"
use core::derive::Derive
use core::meta::{Code, Item}
use core::reflect::{self, Reflect, TypeKind}

pub struct Pair<A> {
    pub a: A,
    pub b: A,
}

pub struct Duo<A> {
    pub left: A,
    pub right: A,
}

pub struct MixedConst<A> {
    pub tag: u8,
    pub item: A,
}

pub struct Wrap<A> {
    pub inner: Pair<A>,
}

pub enum Maybe<A> {
    Nothing,
    Just(A),
}

pub trait CtorReport where Self: * -> * {
    const ARITY: usize
    const FIELDS: usize
    const PARAM_FIELDS: usize
}

pub trait StarReport {
    const FIELDS: usize
    const PARAM_FIELDS: usize
}

pub struct CtorOracle {}
pub struct StarOracle {}

impl Derive<trait CtorReport> for CtorOracle {
    fn derive(_ subject: Type) -> Code<Item> uses (Reflect) {
        let arity = reflect::arity(subject)
        let p = reflect::parameter(subject, 0)
        let k = reflect::kind_of(subject)
        var fc: usize = 0
        var pc: usize = 0
        if k == TypeKind::Struct {
            fc = reflect::field_count(subject)
            var i: usize = 0
            while i < fc {
                let f = reflect::field(subject, i)
                let ft = reflect::field_ty(f)
                if reflect::type_eq(ft, p) {
                    pc += 1
                } else if reflect::app_arg_count(ft) == 1 {
                    let (app_head, app_count) = reflect::decompose_app(ft)
                    let head = reflect::app_head(ft)
                    let arg0 = reflect::app_arg(ft, 0)
                    if reflect::type_eq(app_head, head)
                        && app_count == 1
                        && reflect::type_eq(head, Pair)
                        && reflect::type_eq(arg0, p)
                    {
                        pc += 10
                    }
                }
                i += 1
            }
        } else if k == TypeKind::Enum {
            fc = reflect::variant_count(subject)
            let v1 = reflect::variant(subject, 1)
            let vf = reflect::variant_field(v1, 0)
            if reflect::type_eq(reflect::field_ty(vf), p) {
                pc = 1
            }
        }
        quote {
            const ARITY: usize = ${arity}
            const FIELDS: usize = ${fc}
            const PARAM_FIELDS: usize = ${pc}
        }
    }
}

impl Derive<trait StarReport> for StarOracle {
    fn derive(_ subject: Type) -> Code<Item> uses (Reflect) {
        // Compare the nominal formal, never the still-open impl argument B.
        let constructor = reflect::app_head(subject)
        let fc = reflect::field_count(subject)
        var pc: usize = 0
        var i: usize = 0
        while i < fc {
            let f = reflect::field(constructor, i)
            let ft = reflect::field_ty(f)
            if !reflect::type_eq(ft, u8) {
                pc += 1
            }
            i += 1
        }
        quote {
            const FIELDS: usize = ${fc}
            const PARAM_FIELDS: usize = ${pc}
        }
    }
}

impl CtorReport for Duo with (CtorOracle)
impl CtorReport for MixedConst with (CtorOracle)
impl CtorReport for Wrap with (CtorOracle)
impl CtorReport for Maybe with (CtorOracle)

impl<B> StarReport for Duo<B> with (StarOracle)
impl<B> StarReport for MixedConst<B> with (StarOracle)

// Constructor reflection distinguishes formal parameter `A` from `u8` even
// when later instantiated at `A = u8`.
static_assert(Duo::ARITY == 1)
static_assert(Duo::FIELDS == 2)
static_assert(Duo::PARAM_FIELDS == 2)
static_assert(<Duo<u32> as StarReport>::FIELDS == Duo::FIELDS)
static_assert(<Duo<u32> as StarReport>::PARAM_FIELDS == Duo::PARAM_FIELDS)

static_assert(MixedConst::ARITY == 1)
static_assert(MixedConst::FIELDS == 2)
static_assert(MixedConst::PARAM_FIELDS == 1)
static_assert(<MixedConst<u32> as StarReport>::FIELDS == MixedConst::FIELDS)
static_assert(<MixedConst<u32> as StarReport>::PARAM_FIELDS == MixedConst::PARAM_FIELDS)
static_assert(<MixedConst<u8> as StarReport>::FIELDS == MixedConst::FIELDS)

static_assert(Wrap::ARITY == 1)
static_assert(Wrap::FIELDS == 1)
static_assert(Wrap::PARAM_FIELDS == 10)

static_assert(Maybe::ARITY == 1)
static_assert(Maybe::FIELDS == 2)
static_assert(Maybe::PARAM_FIELDS == 1)
"#;
    assert_ok("unary_ctor_reflection_and_oracle", src);
}

#[test]
fn opaque_parameter_inspection_and_constructor_size_of_refused() {
    let base = r#"
use core::derive::Derive
use core::meta::{Code, Item}
use core::reflect::{self, Reflect}

pub struct Duo<A> {
    pub a: A,
    pub b: A,
}

pub trait BadInspect where Self: * -> * {
    const VAL: usize
}

pub struct BadProv {}
"#;

    let cases = [
        (
            "size_of_param",
            "let v = reflect::size_of(p)",
            "opaque type parameter",
        ),
        (
            "kind_of_param",
            "let _ = reflect::kind_of(p)\nlet v: usize = 0",
            "opaque type parameter",
        ),
        (
            "field_count_param",
            "let v = reflect::field_count(p)",
            "opaque type parameter",
        ),
        (
            "all_fields_visible_param",
            "let _ = reflect::all_fields_visible(p)\nlet v: usize = 0",
            "opaque type parameter",
        ),
        (
            "arity_param",
            "let v = reflect::arity(p)",
            "opaque type parameter",
        ),
        (
            "app_head_param",
            "let _ = reflect::app_head(p)\nlet v: usize = 0",
            "opaque type parameter",
        ),
        (
            "describe_ctor",
            "let v = reflect::describe(subject).size",
            "non-star type constructor",
        ),
        (
            "size_of_ctor",
            "let v = reflect::size_of(subject)",
            "non-star type constructor",
        ),
    ];

    for (label, stmt, expected) in cases {
        let src = format!(
            r#"{base}
impl Derive<trait BadInspect> for BadProv {{
    fn derive(_ subject: Type) -> Code<Item> uses (Reflect) {{
        let p = reflect::parameter(subject, 0)
        {stmt}
        quote {{
            const VAL: usize = ${{v}}
        }}
    }}
}}

impl BadInspect for Duo with (BadProv)
"#
        );
        assert_err_contains(label, &src, expected);
    }
}

#[test]
fn higher_kinded_quotation_comp_and_unary_output_handle() {
    let src = r#"
use core::derive::Derive
use core::meta::{Code, Item}
use core::reflect::{self, Reflect}

pub struct Par1<A> {
    pub value: A,
}

pub struct Pair<A> {
    pub a: A,
    pub b: A,
}

pub struct Comp<G: * -> *, F: * -> *, A> {
    pub inner: G<F<A>>,
}

pub struct Duo<A> {
    pub x: A,
    pub y: A,
}

pub struct Twin<A> {
    pub u: A,
    pub v: A,
}

pub struct Quad<A> {
    pub inner: Pair<A>,
}

pub trait HasRepr where Self: * -> * {
    type Repr: * -> *
}

pub trait HasOut where Self: * -> * {
    type Out: * -> *
}

pub struct ReprDerive {}
pub struct OutDerive<O: * -> *> {}

impl Derive<trait HasRepr> for ReprDerive {
    fn interface(_ subject: Type) -> Code<Item> uses (Reflect) {
        let p = reflect::parameter(subject, 0)
        let fc = reflect::field_count(subject)
        if fc == 2 {
            let f0 = reflect::field_ty(reflect::field(subject, 0))
            let f1 = reflect::field_ty(reflect::field(subject, 1))
            if reflect::type_eq(f0, p) && reflect::type_eq(f1, p) {
                return quote { type Repr = Pair }
            }
        }
        if fc == 1 {
            let f0 = reflect::field_ty(reflect::field(subject, 0))
            let g = reflect::app_head(f0)
            let f: Type<* -> *> = Par1
            return quote { type Repr = Comp<${g}, ${f}> }
        }
        quote { type Repr = Par1 }
    }
}

impl<O: * -> *> Derive<trait HasOut> for OutDerive<O> {
    fn interface(_ subject: Type) -> Code<Item> uses (Reflect) {
        let _ = subject
        quote {
            type Out = ${O}
        }
    }
}

impl HasRepr for Duo with (ReprDerive)
impl HasRepr for Quad with (ReprDerive)
impl HasOut for Duo with (OutDerive<Twin>)

fn check_duo(_ x: <Duo as HasRepr>::Repr<u8>) -> u8 {
    x.a + x.b
}

fn check_quad(_ x: <Quad as HasRepr>::Repr<u8>) -> u8 {
    x.inner.a.value + x.inner.b.value
}

fn check_out(_ x: <Duo as HasOut>::Out<u8>) -> u8 {
    x.u + x.v
}

static_assert(check_duo(Pair { a: 2, b: 3 }) == 5)
static_assert(check_quad(Comp { inner: Pair { a: Par1 { value: 4 }, b: Par1 { value: 6 } } }) == 10)
static_assert(check_out(Twin { u: 7, v: 8 }) == 15)
"#;
    assert_ok("hk_quote_comp_and_unary_o", src);
}

#[test]
fn box1_loop_and_located_shape_refusal_diagnostics() {
    let base = r#"
use core::derive::Derive
use core::meta::{self, Code, DiagSite, Item}
use core::reflect::{self, Reflect, TypeKind}

pub struct Pair<A> {
    pub a: A,
    pub b: A,
}

pub struct ExtBox<A> {
    pub inner: A,
}

pub struct Box1<A> {
    pub inner: ExtBox<A>,
}

pub struct Empty<A> {}

pub trait ShapeCheck where Self: * -> * {
    const OK: bool
}

pub struct ShapeProv {}

impl Derive<trait ShapeCheck> for ShapeProv {
    fn derive(_ subject: Type) -> Code<Item> uses (Reflect) {
        if reflect::kind_of(subject) != TypeKind::Struct {
            meta::fail(DiagSite::Type(subject), "expected struct constructor")
        }
        let fc = reflect::field_count(subject)
        if fc == 0 {
            meta::fail(DiagSite::Type(subject), "empty container shape is unsupported")
        }
        let p = reflect::parameter(subject, 0)
        var i: usize = 0
        while i < fc {
            let f = reflect::field(subject, i)
            let ft = reflect::field_ty(f)
            if !reflect::type_eq(ft, p) {
                let head = reflect::app_head(ft)
                if reflect::type_eq(head, subject) {
                    meta::fail(DiagSite::Field(f), "recursive container shape is unsupported")
                }
                if !reflect::type_eq(head, Pair) {
                    meta::fail(DiagSite::Field(f), "unsupported container field head")
                }
            }
            i += 1
        }
        quote {
            const OK: bool = true
        }
    }
}
"#;

    let box1_src = format!("{base}\nimpl ShapeCheck for Box1 with (ShapeProv)\n");
    assert_err_contains(
        "refusal_box1",
        &box1_src,
        "unsupported container field head",
    );

    let loop_src = format!(
        "{base}\npub struct Loop<A> {{\n    pub next: Loop<A>,\n}}\nimpl ShapeCheck for Loop with (ShapeProv)\n"
    );
    // The ordinary recursive-type error alone does not exercise the provider.
    let (_, formatted, diagnostics) = file_diagnostics("refusal_loop", &loop_src);
    let report = diagnostics
        .iter()
        .find(|diag| {
            diag.severity == Severity::Error
                && diag.message == "recursive container shape is unsupported"
        })
        .unwrap_or_else(|| panic!("missing provider refusal:\n{formatted}"));
    let field = report
        .sub_diagnostics
        .iter()
        .find(|label| label.is_primary())
        .and_then(|label| label.span.as_ref())
        .expect("the provider must identify the recursive field");
    assert_eq!(
        &loop_src[std::ops::Range::<usize>::from(field.range)],
        "pub next: Loop<A>"
    );

    let empty_src = format!("{base}\nimpl ShapeCheck for Empty with (ShapeProv)\n");
    assert_err_contains(
        "refusal_empty",
        &empty_src,
        "empty container shape is unsupported",
    );
}

#[test]
fn three_package_unsafe_trust_and_derive_body_evidence() {
    let run_matrix = |mid_grants_u: bool| {
        let tmp = tempfile::tempdir().expect("tempdir");
        let u_dir = tmp.path().join("u");
        let mid_dir = tmp.path().join("mid");
        let deny_dir = tmp.path().join("deny");
        let grant_dir = tmp.path().join("grant");
        let cold_dir = tmp.path().join("cold");
        for d in [&u_dir, &mid_dir, &deny_dir, &grant_dir, &cold_dir] {
            std::fs::create_dir_all(d.join("src")).unwrap();
        }

        std::fs::write(
            u_dir.join("fe.toml"),
            "[ingot]\nname = \"u\"\nversion = \"0.1.0\"\n",
        )
        .unwrap();
        std::fs::write(
            u_dir.join("src/lib.fe"),
            r#"
pub fn choose<A>() -> usize {
    unsafe { 2 }
}

pub struct UMark {}
"#,
        )
        .unwrap();

        let mid_u_dep = if mid_grants_u {
            "u = { path = \"../u\", allow_unsafe = true }"
        } else {
            "u = { path = \"../u\" }"
        };
        std::fs::write(
            mid_dir.join("fe.toml"),
            format!(
                "[ingot]\nname = \"mid\"\nversion = \"0.1.0\"\n\n[dependencies]\n{mid_u_dep}\n"
            ),
        )
        .unwrap();
        std::fs::write(
            mid_dir.join("src/lib.fe"),
            r#"
use core::derive::Derive
use core::meta::{Code, Item}
use core::reflect::{self, Reflect}
use u::choose

pub struct Duo<A> {
    pub a: A,
    pub b: A,
}

pub trait Width where Self: * -> * {
    fn width<A>() -> usize
}

pub struct W {}

impl Derive<trait Width> for W {
    fn derive(_ subject: Type) -> Code<Item> uses (Reflect) {
        let _ = reflect::arity(subject)
        quote {
            fn width<A>() -> usize {
                choose<A>()
            }
        }
    }
}

impl Width for Duo with (W)

pub fn through<A>() -> usize {
    Duo::width<A>()
}
"#,
        )
        .unwrap();

        std::fs::write(
            deny_dir.join("fe.toml"),
            "[ingot]\nname = \"deny\"\nversion = \"0.1.0\"\n\n[dependencies]\nmid = { path = \"../mid\" }\n",
        )
        .unwrap();
        std::fs::write(
            deny_dir.join("src/lib.fe"),
            r#"
pub struct Label {}

pub fn run() -> usize {
    mid::through<Label>()
}
"#,
        )
        .unwrap();

        let grant_deps = if mid_grants_u {
            "mid = { path = \"../mid\", allow_unsafe = true }"
        } else {
            "mid = { path = \"../mid\" }\nu = { path = \"../u\", allow_unsafe = true }"
        };
        std::fs::write(
            grant_dir.join("fe.toml"),
            format!(
                "[ingot]\nname = \"grant\"\nversion = \"0.1.0\"\n\n[dependencies]\n{grant_deps}\n"
            ),
        )
        .unwrap();
        std::fs::write(
            grant_dir.join("src/lib.fe"),
            r#"
pub struct Label {}

pub fn run() -> usize {
    mid::through<Label>()
}
"#,
        )
        .unwrap();

        std::fs::write(
            cold_dir.join("fe.toml"),
            "[ingot]\nname = \"cold\"\nversion = \"0.1.0\"\n\n[dependencies]\nmid = { path = \"../mid\" }\n",
        )
        .unwrap();
        std::fs::write(
            cold_dir.join("src/lib.fe"),
            r#"
pub fn idle() -> usize {
    1
}
"#,
        )
        .unwrap();

        // 1. deny: must report 16-0015 naming `u` when root does not trust `u` or `mid`.
        {
            let url = Url::from_directory_path(&deny_dir).unwrap();
            let mut db = DriverDataBase::default();
            assert!(!fe_driver::init_ingot(&mut db, &url));
            let gen_diags = ingot_gen_diags(&db, &url);
            assert!(
                gen_diags.is_empty(),
                "deny generation failed:\n{}",
                db.format_complete_diagnostics(&gen_diags)
            );
            let ingot = db.workspace().containing_ingot(&db, url).unwrap();
            let mir_diags = db.mir_diagnostics_for_ingot(ingot);
            let formatted = db.format_complete_diagnostics(&mir_diags);
            let trust_errors: Vec<_> = mir_diags
                .iter()
                .filter(|d| d.severity == Severity::Error && d.error_code.to_string() == "16-0015")
                .collect();
            assert_eq!(
                trust_errors.len(),
                1,
                "expected exactly one 16-0015 in deny (mid_grants_u={mid_grants_u}), got:\n{formatted}"
            );
            assert!(
                formatted.contains("`u`"),
                "expected 16-0015 to name `u`, got:\n{formatted}"
            );
        }

        // 2. grant: silent pass (direct grant on `u`, or transitive grant via `mid`).
        {
            let url = Url::from_directory_path(&grant_dir).unwrap();
            let mut db = DriverDataBase::default();
            assert!(!fe_driver::init_ingot(&mut db, &url));
            let gen_diags = ingot_gen_diags(&db, &url);
            assert!(
                gen_diags.is_empty(),
                "grant generation failed:\n{}",
                db.format_complete_diagnostics(&gen_diags)
            );
            let ingot = db.workspace().containing_ingot(&db, url).unwrap();
            let mir_diags = db.mir_diagnostics_for_ingot(ingot);
            let formatted = db.format_complete_diagnostics(&mir_diags);
            assert!(
                mir_diags.iter().all(|d| d.severity != Severity::Error),
                "expected grant to pass (mid_grants_u={mid_grants_u}), got:\n{formatted}"
            );
        }

        // 3. cold: inactive, silent pass.
        {
            let url = Url::from_directory_path(&cold_dir).unwrap();
            let mut db = DriverDataBase::default();
            assert!(!fe_driver::init_ingot(&mut db, &url));
            let gen_diags = ingot_gen_diags(&db, &url);
            assert!(
                gen_diags.is_empty(),
                "cold generation failed:\n{}",
                db.format_complete_diagnostics(&gen_diags)
            );
            let ingot = db.workspace().containing_ingot(&db, url).unwrap();
            let mir_diags = db.mir_diagnostics_for_ingot(ingot);
            let formatted = db.format_complete_diagnostics(&mir_diags);
            assert!(
                mir_diags.iter().all(|d| d.severity != Severity::Error),
                "expected cold to pass (mid_grants_u={mid_grants_u}), got:\n{formatted}"
            );
        }
    };

    run_matrix(false);
    run_matrix(true);
}

#[test]
fn derive_body_denies_untrusted_unsafe_dependency() {
    let tmp = tempfile::tempdir().expect("tempdir");
    let u_dir = tmp.path().join("u");
    let app_dir = tmp.path().join("app");
    std::fs::create_dir_all(u_dir.join("src")).unwrap();
    std::fs::create_dir_all(app_dir.join("src")).unwrap();

    std::fs::write(
        u_dir.join("fe.toml"),
        "[ingot]\nname = \"u\"\nversion = \"0.1.0\"\n",
    )
    .unwrap();
    std::fs::write(
        u_dir.join("src/lib.fe"),
        r#"
pub fn unsafe_const() -> usize {
    unsafe { 4 }
}
"#,
    )
    .unwrap();

    std::fs::write(
        app_dir.join("fe.toml"),
        "[ingot]\nname = \"app\"\nversion = \"0.1.0\"\n\n[dependencies]\nu = { path = \"../u\" }\n",
    )
    .unwrap();
    std::fs::write(
        app_dir.join("src/lib.fe"),
        r#"
use core::derive::Derive
use core::meta::{Code, Item}
use core::reflect::Reflect
use u::unsafe_const

pub trait Bad {
    const N: usize
}

pub struct BadP {}

impl Derive<trait Bad> for BadP {
    fn derive(_ subject: Type) -> Code<Item> uses (Reflect) {
        let _ = subject
        let n = unsafe_const()
        quote {
            const N: usize = ${n}
        }
    }
}

pub struct Local {}
impl Bad for Local with (BadP)
"#,
    )
    .unwrap();

    let app_url = Url::from_directory_path(&app_dir).unwrap();
    let mut deny_db = DriverDataBase::default();
    assert!(!fe_driver::init_ingot(&mut deny_db, &app_url));
    let deny_gen_diags = ingot_gen_diags(&deny_db, &app_url);
    let deny_formatted = deny_db.format_complete_diagnostics(&deny_gen_diags);
    assert!(
        !deny_gen_diags.is_empty()
            && deny_formatted.contains("`u`")
            && deny_formatted.contains("unsafe"),
        "expected untrusted derive-body unsafe call to be rejected, got:\n{deny_formatted}"
    );
}

#[test]
fn higher_kinded_type_erasure_does_not_leak_outside_reflect_or_direct_quote_hole() {
    // 1. Generic `R: Reflect` trait bound (without `uses (Reflect)`) must NOT erase `Pair: * -> *` to `Type`.
    let leak_bound = r#"
use core::reflect::Reflect

struct Pair<A> {
    pub a: A,
    pub b: A,
}

fn leak<R: Reflect>() -> Type {
    Pair
}
"#;
    assert_err_contains("hk_erasure_leak_bound", leak_bound, "8-0000");

    // 2. Plain function returning `Type` must reject `Pair: * -> *`.
    let plain_bad = r#"
struct Pair<A> {
    pub a: A,
    pub b: A,
}

fn bad() -> Type {
    Pair
}
"#;
    assert_err_contains("hk_erasure_plain_bad", plain_bad, "8-0000");

    // 3. Call argument inside a quote type hole (`${take_type(Pair)}`) must NOT inherit direct-hole erasure.
    let nested_hole_call = r#"
use core::meta::{Code, Item}

struct Pair<A> {
    pub a: A,
    pub b: A,
}

fn take_type(_ t: Type) -> Type {
    t
}

fn bad_quote() -> Code<Item> {
    quote {
        type X = ${take_type(Pair)}
    }
}
"#;
    assert_err_contains("hk_erasure_nested_hole_call", nested_hole_call, "8-0000");

    // 4. Incomplete compile-time type application `Comp<Pair>` must be rejected in pure `Type` context.
    let incomplete_app = r#"
struct Pair<A> {
    pub a: A,
    pub b: A,
}

struct Comp<G: * -> *, F: * -> *, A> {
    pub inner: G<F<A>>,
}

fn make(_ g: Type<* -> *>) -> Type {
    Comp<g>
}

type Bad = make(Pair)
"#;
    assert_err_contains("hk_erasure_incomplete_app", incomplete_app, "8-0000");
}

#[test]
fn record_reflected_ty_opens_unapplied_unary_constructor_fields_for_evidence() {
    let tmp = tempfile::tempdir().expect("tempdir");
    let u_dir = tmp.path().join("u");
    let mid_dir = tmp.path().join("mid");
    std::fs::create_dir_all(u_dir.join("src")).unwrap();
    std::fs::create_dir_all(mid_dir.join("src")).unwrap();

    std::fs::write(
        u_dir.join("fe.toml"),
        "[ingot]\nname = \"u\"\nversion = \"0.1.0\"\n",
    )
    .unwrap();
    std::fs::write(
        u_dir.join("src/lib.fe"),
        r#"
pub struct Foreign<A> {
    pub value: A,
}
"#,
    )
    .unwrap();

    std::fs::write(
        mid_dir.join("fe.toml"),
        "[ingot]\nname = \"mid\"\nversion = \"0.1.0\"\n\n[dependencies]\nu = { path = \"../u\" }\n",
    )
    .unwrap();
    std::fs::write(
        mid_dir.join("src/lib.fe"),
        r#"
use core::derive::Derive
use core::meta::{Code, Item}
use core::reflect::{self, Reflect}
use u::Foreign

pub struct Duo<A> {
    pub hidden: Foreign<A>,
}

pub trait ArityOnly where Self: * -> * {
    const N: usize
}

pub struct ArityProv {}

impl Derive<trait ArityOnly> for ArityProv {
    fn derive(_ subject: Type) -> Code<Item> uses (Reflect) {
        let n = reflect::arity(subject)
        quote {
            const N: usize = ${n}
        }
    }
}

impl ArityOnly for Duo with (ArityProv)
static_assert(Duo::N == 1)
"#,
    )
    .unwrap();

    let u_url = Url::from_directory_path(&u_dir).unwrap();
    let mid_url = Url::from_directory_path(&mid_dir).unwrap();
    let mut db = DriverDataBase::default();
    assert!(!fe_driver::init_ingot(&mut db, &mid_url));
    let gen_diags = ingot_gen_diags(&db, &mid_url);
    assert!(
        gen_diags.is_empty(),
        "unexpected generation diags:\n{}",
        db.format_complete_diagnostics(&gen_diags)
    );
    let mid_ingot = db.workspace().containing_ingot(&db, mid_url).unwrap();
    let lib_file = mid_ingot.root_file(&db).expect("root file");
    let slot = RequestSlot {
        file: lib_file,
        kind: RequestKind::Derive,
        ordinal: 0,
    };
    let hir::core::generation::RequestEvalOutcome::Ok(body) =
        eval_derive_body(&db, mid_ingot, slot)
    else {
        panic!("expected eval_derive_body to succeed");
    };
    assert!(
        body.reflected_ingots.contains(&u_url),
        "expected unapplied unary constructor `Duo` to record transitive field ingot `u`, got {:?}",
        body.reflected_ingots
    );
}

#[test]
fn partial_constructors_keep_their_arguments_across_packages() {
    let tmp = tempfile::tempdir().expect("tempdir");
    let write_ingot = |name: &str, dependencies: &str, source: &str| {
        let dir = tmp.path().join(name);
        std::fs::create_dir_all(dir.join("src")).unwrap();
        let manifest = format!("[ingot]\nname = \"{name}\"\nversion = \"0.1.0\"\n{dependencies}");
        std::fs::write(dir.join("fe.toml"), manifest).unwrap();
        std::fs::write(dir.join("src/lib.fe"), source).unwrap();
        Url::from_directory_path(dir).unwrap()
    };
    // The consumer needs the completed interface of the first generator.
    write_ingot(
        "sample",
        "",
        r#"
use core::meta::{Code, Item, Generate}
use core::reflect::{self, Reflect}
pub type Pair = (u8, u16)
pub struct Record<A, B = u16> {}
pub type First<F: * -> * -> *> = F<u8>
pub struct Hold<G: * -> *> {}
pub struct Head {}
impl Generate for Head {
    fn generate() -> Code<Item> uses (Reflect) {
        let pair = reflect::app_head(Pair)
        let record = reflect::app_head(Record<u8, bool>)
        quote {
            pub type TupleHead = Hold<First<${pair}>>
            pub type RecordHead = Hold<First<${record}>>
            pub type Defaulted = ${record}<u8>
        }
    }
}
pub mod heads with (Head)
"#,
    );

    let app_url = write_ingot(
        "app",
        "[dependencies]\nsample = { path = \"../sample\" }\n",
        r#"
use core::meta::{Code, Item, Generate}
use core::reflect::{self, Reflect}
pub struct Apply {}
impl Generate for Apply {
    fn generate() -> Code<Item> uses (Reflect) {
        let pair = reflect::app_arg(sample::heads::TupleHead, 0)
        let record = reflect::app_arg(sample::heads::RecordHead, 0)
        quote {
            pub type Out = ${pair}<bool>
            pub type Kept = sample::Hold<${record}>
            pub type Filled = ${record}<bool>
        }
    }
}
pub mod values with (Apply)
fn same(_ v: values::Out) -> (u8, bool) { v }
fn kept(_ v: own values::Kept) -> sample::heads::RecordHead { v }
fn filled(_ v: own values::Filled) -> sample::Record<u8, bool> { v }
fn defaulted(_ v: own sample::heads::Defaulted) -> sample::Record<u8, u16> { v }
"#,
    );

    let mut db = DriverDataBase::default();
    assert!(!fe_driver::init_ingot(&mut db, &app_url));

    let gen_diags = ingot_gen_diags(&db, &app_url);
    assert!(
        gen_diags.is_empty(),
        "unexpected generation diagnostics:\n{}",
        db.format_complete_diagnostics(&gen_diags)
    );

    let app_ingot = db
        .workspace()
        .containing_ingot(&db, app_url)
        .expect("app ingot");
    let app_file = app_ingot.root_file(&db).expect("app root file");
    let file_diags = db.run_on_top_mod(db.top_mod(app_file));
    assert!(
        !file_diags.has_errors(&db),
        "{}",
        file_diags.format_diags(&db)
    );
    let mir_diags = db.mir_diagnostics_for_top_mod(db.top_mod(app_file));
    assert!(
        !mir_diags.iter().any(|d| d.severity == Severity::Error),
        "{}",
        db.format_complete_diagnostics(&mir_diags)
    );
}

#[test]
fn const_param_arity_and_parameter_refusal_and_non_unary_kind_of() {
    let ok_src = r#"
use core::derive::Derive
use core::meta::{Code, Item}
use core::reflect::{self, Reflect, TypeKind}

pub struct VecN<const N: usize> {}
pub struct Mix<const N: usize, A> {
    pub a: A,
}
pub struct Either<A, B> {
    pub a: A,
    pub b: B,
}

pub trait Check {
    const VEC_ARITY: usize
    const MIX_ARITY: usize
    const EITHER_IS_OTHER: bool
}

pub struct Prov {}

impl Derive<trait Check> for Prov {
    fn derive(_ subject: Type) -> Code<Item> uses (Reflect) {
        let _ = subject
        let va = reflect::arity(VecN)
        let ma = reflect::arity(Mix)
        let p = reflect::parameter(Mix, 1)
        core::assert(reflect::type_eq(p, reflect::parameter(Mix, 1)))
        core::assert(!reflect::type_eq(p, reflect::parameter(Either, 1)))
        core::assert(!reflect::type_eq(reflect::parameter(Either, 0), reflect::parameter(Either, 1)))
        let eo = reflect::kind_of(Either) == TypeKind::Other
        quote {
            const VEC_ARITY: usize = ${va}
            const MIX_ARITY: usize = ${ma}
            const EITHER_IS_OTHER: bool = ${eo}
        }
    }
}

pub struct S {}
impl Check for S with (Prov)

static_assert(S::VEC_ARITY == 1)
static_assert(S::MIX_ARITY == 2)
static_assert(S::EITHER_IS_OTHER)
"#;
    assert_ok("const_param_arity_and_either_other", ok_src);

    let bad_const_param = r#"
use core::derive::Derive
use core::meta::{Code, Item}
use core::reflect::{self, Reflect}

pub struct VecN<const N: usize> {}

pub trait Check {
    const OK: bool
}

pub struct Prov {}

impl Derive<trait Check> for Prov {
    fn derive(_ subject: Type) -> Code<Item> uses (Reflect) {
        let _ = subject
        let _ = reflect::parameter(VecN, 0)
        quote {
            const OK: bool = true
        }
    }
}

pub struct S {}
impl Check for S with (Prov)
"#;
    assert_err_contains(
        "const_param_refused_in_parameter",
        bad_const_param,
        "const generic parameter",
    );

    let bad_const_app_arg = r#"
use core::derive::Derive
use core::meta::{Code, Item}
use core::reflect::{self, Reflect}

pub struct VecN<const N: usize> {}

pub trait Check {
    const OK: bool
}

pub struct Prov {}

impl Derive<trait Check> for Prov {
    fn derive(_ subject: Type) -> Code<Item> uses (Reflect) {
        let _ = subject
        let _ = reflect::app_arg(VecN<4>, 0)
        quote {
            const OK: bool = true
        }
    }
}

pub struct S {}
impl Check for S with (Prov)
"#;
    assert_err_contains(
        "const_arg_refused_in_app_arg",
        bad_const_app_arg,
        "const generic argument",
    );

    let phantom = bad_const_app_arg
        .replace("VecN<const N: usize>", "Phantom<T>")
        .replace("VecN<4>", "Phantom<Type>");
    assert_err_contains(
        "phantom_type_arg",
        &phantom,
        "compile-time-only type cannot be a `Type` value",
    );
}

#[test]
fn spliced_kind_declaration() {
    assert_ok(
        "spliced_kind",
        r#"
use core::meta::{Code, Item, Generate, ident_of}
use core::reflect::Reflect
pub struct Gen {}
impl Generate for Gen {
    fn generate() -> Code<Item> uses (Reflect) {
        let k = ident_of([75])
        quote { pub trait Example<kind ${k}, F: K -> *> { fn probe() } }
    }
}
pub mod generated with (Gen)
"#,
    );
}

#[test]
fn constructor_in_ordinary_call_with_reflect() {
    assert_err_contains(
        "plain_call",
        r#"
use core::reflect::Reflect
struct Pair<A> { pub a: A }
fn plain(_ t: Type) -> Type { t }
fn leak() -> Type uses (Reflect) { plain(Pair) }
"#,
        "8-0000",
    );
}

#[test]
fn unary_evidence_growth() {
    assert_ok(
        "unary_growth",
        r#"
use core::reflect::{self, Reflect}
struct Tag<T> {}
struct Nest<T> { pub inner: Tag<Nest<(T, T)>> }
const N: usize uses (Reflect) = reflect::arity(Nest)
static_assert(N == 1)
"#,
    );
}

#[test]
fn nested_foreign_formals_preserve_identity() {
    assert_ok(
        "nested_formal",
        r#"
use core::reflect::{self, Reflect}
pub struct Pair<A> { pub a: A }
pub struct Boxed<T> { pub inner: Pair<T> }
pub struct Higher<F: * -> *> {}
fn probe() -> bool uses (Reflect) {
    let nested = reflect::field_ty(reflect::field(Boxed, 0))
    core::assert(reflect::type_eq(nested, reflect::field_type(Boxed, 0)))
    core::assert(reflect::type_eq(reflect::field_type(Pair, 0), reflect::parameter(Pair, 0)))
    let f = reflect::parameter(Higher, 0)
    reflect::type_eq(f, reflect::parameter(Higher, 0))
        && reflect::type_eq(reflect::app_head(nested), Pair)
        && reflect::app_arg_count(nested) == 1
        && reflect::type_eq(reflect::app_arg(nested, 0), reflect::parameter(Boxed, 0))
}
const OK: bool uses (Reflect) = probe()
static_assert(OK)
"#,
    );
}

#[test]
fn hook_capability_uses_resolved_trait_identity() {
    let src = r#"
use core::meta::{Generate, Item, Code}
use core::reflect::Reflect as Inspect
pub struct G {}
impl Generate for G {
    fn generate() -> Code<Item> uses (Inspect) {
        let n = core::reflect::arity(u8)
        quote { pub const N: usize = ${n} }
    }
}
pub mod generated with (G)
static_assert(generated::N == 0)
"#;
    assert_ok("resolved_cap", src);
    assert_err_contains(
        "shadowed_cap",
        &src.replace(
            "use core::reflect::Reflect as Inspect",
            "pub trait Inspect {}",
        ),
        "may only use",
    );
}

#[test]
fn partial_type_value_keeps_its_remaining_const_parameter() {
    let src = r#"
use core::reflect::{self, Reflect}
mod m {
    pub struct Buf<T, const N: usize> { pub data: [T; N] }
}
fn inspect(_ t: Type) -> bool uses (Reflect) {
    var f = m::Buf<t>
    f = m::Buf<u8>
    reflect::arity(f) == 1 && reflect::type_eq(f, m::Buf<u8>)
}
const OK: bool uses (Reflect) = inspect(bool)
static_assert(OK)
"#;
    assert_ok("partial_const_parameter", src);
    assert_err_contains(
        "filled_const_parameter",
        &src.replace("f = m::Buf<u8>", "f = m::Buf<u8, 4>"),
        "8-0000",
    );
}

#[test]
fn qualified_constructor_arity() {
    assert_ok(
        "qualified_arity",
        r#"
use core::reflect::{self, Reflect}
mod m {
    pub struct Box<T> { pub x: T }
    pub struct Pair<A, B> { pub a: A, pub b: B }
}
const FULL: usize uses (Reflect) = reflect::arity(m::Box<u8>)
const PARTIAL: usize uses (Reflect) = reflect::arity(m::Pair<u8>)
static_assert(FULL == 0)
static_assert(PARTIAL == 1)
const N: usize uses (Reflect) = reflect::arity(m::Box)
static_assert(N == 1)
"#,
    );
}

fn quoted_head(input: &str, output: &str) -> String {
    r#"
use core::meta::{Code, Item, Generate}
use core::reflect::{self, Reflect}
pub type Pair = (u8, u16)
pub type Pointer = *u8
pub type Bytes = [u8; 2]
pub type ApplyOne<F: * -> *> = F<u16>
pub type ApplyTwo<F: * -> * -> *> = F<u16, u8>
pub struct Box<T = u8> { pub x: T }
pub struct Gen {}
impl Generate for Gen {
    fn generate() -> Code<Item> uses (Reflect) {
        let head = reflect::app_head(INPUT)
        quote { pub type Out = OUTPUT }
    }
}
pub mod generated with (Gen)
"#
    .replace("INPUT", input)
    .replace("OUTPUT", output)
}

#[test]
fn reflected_tuple_head_requires_arguments() {
    assert_err_contains(
        "tuple_head",
        &quoted_head("Pair", "${head}"),
        "expected `*` kind",
    );
}

#[test]
fn reflected_default_head_requires_arguments() {
    assert_err_contains(
        "default_head",
        &quoted_head("Box<u16>", "${head}"),
        "expected `*` kind",
    );
}

#[test]
fn direct_defaulted_type_head_keeps_explicit_arguments_ahead_of_defaults() {
    assert_ok(
        "direct_defaulted_type_head",
        r#"
use core::meta::{Code, Generate, Item}
use core::reflect::{self, Reflect}

pub struct Box<T = u8> {}
pub mod defs { pub struct Box<T = u8> {} }
pub struct Factory {}
impl Generate for Factory {
    fn generate() -> Code<Item> uses (Reflect) {
        let head = reflect::app_head(Box<u16>)
        quote {
            pub type Applied = ${Box}<bool>
            pub type Defaulted = ${Box}
            pub type Empty = ${Box}<>
            pub type Reflected = ${head}<>
            pub type Qualified = ${defs::Box}<bool>
        }
    }
}
pub mod generated with (Factory)
fn applied(_ value: own generated::Applied) -> Box<bool> { value }
fn defaulted(_ value: own generated::Defaulted) -> Box<u8> { value }
fn empty_list(_ value: own generated::Empty) -> Box<> { value }
fn from_head(_ value: own generated::Reflected) -> Box<u8> { value }
fn qualified(_ value: own generated::Qualified) -> defs::Box<bool> { value }
"#,
    );

    let completed = r#"
use core::meta::{Code, Generate, Item}
use core::reflect::Reflect

pub struct Box<T = u8> {}
pub type Pre = Box<u16>
pub struct Factory {}
impl Generate for Factory {
    fn generate() -> Code<Item> uses (Reflect) {
        quote { pub type Applied = ${Pre}<bool> }
    }
}
pub mod generated with (Factory)
"#;
    assert_err_contains(
        "aliased_defaulted_type_head",
        completed,
        "type application splice requires a constructor",
    );
    assert_err_contains(
        "explicitly_defaulted_type_head",
        &completed.replace("${Pre}", "${Box<>}"),
        "type application splice requires a constructor",
    );
}

#[test]
fn projected_constructor_keeps_supplied_arguments_in_a_splice() {
    let source = |head: &str, kind: &str, repr: &str, expected: &str| {
        format!(
            r#"
use core::meta::{{Code, Generate, Item}}
use core::reflect::Reflect

pub struct Box<T> {{}}
pub struct Pair<A, T> {{}}
pub struct Source {{}}
pub trait HasRepr {{ type Repr{kind} }}
impl HasRepr for Source {{ type Repr = {repr} }}

pub struct Factory {{}}
impl Generate for Factory {{
    fn generate() -> Code<Item> uses (Reflect) {{
        quote {{ pub type Out = ${{{head}}}<bool> }}
    }}
}}
pub mod generated with (Factory)
fn check(_ input: own generated::Out) -> {expected} {{ input }}
"#
        )
    };
    for (label, head) in [
        ("direct", "Source::Repr"),
        ("qualified", "<Source as HasRepr>::Repr"),
    ] {
        assert_ok(
            &format!("partial_{label}"),
            &source(head, ": * -> *", "Pair<u8>", "Pair<u8, bool>"),
        );
        assert_err_contains(
            &format!("closed_{label}"),
            &source(head, "", "Box<u8>", "Box<bool>"),
            "type application splice requires a constructor",
        );
    }
}

#[test]
fn completed_captured_types_stay_closed_and_open_heads_apply() {
    let completed = r#"
use core::meta::{Code, Generate, Item}
use core::reflect::Reflect

pub struct Box<T> {}
pub struct Make<F> {}
impl<F> Generate for Make<F> {
    fn generate() -> Code<Item> uses (Reflect) {
        quote { pub type Out = F<bool> }
    }
}
pub mod generated with (Make<Box<u16>>)
"#;
    assert_err_contains(
        "completed_captured_type",
        completed,
        "type application requires an unapplied constructor",
    );
    assert_err_contains(
        "completed_captured_type_empty_args",
        &completed.replace("F<bool>", "F<>"),
        "type application requires an unapplied constructor",
    );

    assert_ok(
        "open_captured_type_constructor",
        r#"
use core::meta::{Code, Generate, Item}
use core::reflect::Reflect

pub struct Box<T> {}
pub struct Make<F: * -> *> {}
impl<F: * -> *> Generate for Make<F> {
    fn generate() -> Code<Item> uses (Reflect) {
        quote { pub type Out = F<bool> }
    }
}
pub mod generated with (Make<Box>)
fn as_bool(_ value: own generated::Out) -> Box<bool> { value }
"#,
    );
}

#[test]
fn captured_projection_preserves_its_remaining_kind() {
    let source = r#"
use core::derive::Derive
use core::meta::{Code, Item}
use core::reflect::Reflect

pub trait HasRepr { type Repr: * -> * }
pub trait HasOut { type Out }
pub struct Holder<T> {}
pub struct Make<F: * -> *> {}

impl<F: * -> *> Derive<trait HasOut> for Make<F> {
    fn interface(_ subject: Type) -> Code<Item> uses (Reflect) {
        quote { type Out = F<bool> }
    }
}
impl<T: HasRepr> HasOut for Holder<T> with (Make<T::Repr>)

pub struct Box<A> {}
pub struct Source {}
impl HasRepr for Source { type Repr = Box }
fn check(_ x: own <Holder<Source> as HasOut>::Out) -> Box<bool> { x }
"#;
    assert_ok("captured_constructor_projection", source);
    assert_ok(
        "spliced_constructor_projection",
        &source.replace("F<bool>", "${F}<bool>"),
    );

    let completed = source
        .replace(": * -> *", "")
        .replace("type Repr = Box", "type Repr = Box<u16>");
    assert_err_contains(
        "completed_captured_projection",
        &completed,
        "incorrect number of generic arguments for `Repr`",
    );
}

#[test]
fn partially_applied_constructor_arguments_preserve_argument_order() {
    let projected = r#"
use core::derive::Derive
use core::meta::{Code, Item}
use core::reflect::Reflect

pub trait HasRepr { type Repr: * -> * -> * }
pub trait HasOut { type Out }
pub struct Holder<T> {}
pub struct Make<F: * -> *> {}

impl<F: * -> *> Derive<trait HasOut> for Make<F> {
    fn interface(_ subject: Type) -> Code<Item> uses (Reflect) {
        quote { type Out = F<bool> }
    }
}
impl<T: HasRepr> HasOut for Holder<T> with (Make<T::Repr<u8>>)

pub struct Pair<A, B> {}
pub struct Source {}
impl HasRepr for Source { type Repr = Pair }
fn check(_ x: own <Holder<Source> as HasOut>::Out) -> Pair<u8, bool> { x }
"#;
    assert_ok("partially_applied_projected_constructor", projected);
    assert_ok(
        "spliced_partially_applied_projected_constructor",
        &projected.replace("F<bool>", "${F}<bool>"),
    );
    assert_err_contains(
        "reversed_partially_applied_projected_constructor",
        &projected.replace("Pair<u8, bool> { x }", "Pair<bool, u8> { x }"),
        "8-0000",
    );

    let complete = projected
        .replace("F: * -> *", "F")
        .replace("T::Repr<u8>", "T::Repr<u8, bool>");
    assert_ok(
        "completed_associated_type",
        &complete.replace("F<bool>", "F"),
    );
    assert_err_contains(
        "overapplied_associated_type",
        &complete,
        "incorrect number of generic arguments for `Repr`",
    );

    assert_ok(
        "partially_applied_header_constructor",
        r#"
use core::derive::Derive
use core::meta::{Code, Item}
use core::reflect::Reflect

pub trait HasOut { type Out }
pub struct Holder<T: * -> * -> *> {}
pub struct Make<F: * -> *> {}

impl<F: * -> *> Derive<trait HasOut> for Make<F> {
    fn interface(_ subject: Type) -> Code<Item> uses (Reflect) {
        quote { type Out = F<bool> }
    }
}
impl<T: * -> * -> *> HasOut for Holder<T> with (Make<T<u8>>)

pub struct Pair<A, B> {}
fn check(_ x: own <Holder<Pair> as HasOut>::Out) -> Pair<u8, bool> { x }
"#,
    );
}

#[test]
fn reflected_unused_tuple_operand() {
    assert_err_contains(
        "unused_tuple",
        r#"
use core::reflect::{self, Reflect}
struct Box<T> { x: T }
fn probe() -> bool uses (Reflect) {
    let h = reflect::app_head(Box<u8>)
    let t: Type = (h, u8)
    true
}
const OK: bool uses (Reflect) = probe()
static_assert(OK)
"#,
        "tuple type construction requires",
    );
}

#[test]
fn reflected_opaque_aggregate() {
    let (errors, formatted) = check_single_file(
        "opaque_pair",
        r#"
use core::reflect::{self, Reflect}
struct Box<T> { x: T }
const PAIR: (Type, usize) uses (Reflect) = reflect::decompose_app(Box<u8>)
const OK: bool uses (Reflect) = reflect::type_eq(PAIR.0, Box)
"#,
    );
    assert!(
        errors && formatted.contains("3-0099") && !formatted.contains("3-0051"),
        "{formatted}"
    );
}

#[test]
fn reflected_heads_apply_in_higher_kinded_positions() {
    for (input, output, expected) in [
        ("Pair", "${head}<u16, u8>", "(u16, u8)"),
        ("Box<u16>", "${head}<u32>", "Box<u32>"),
        ("Bytes", "${head}<u16, 3>", "[u16; 3]"),
        ("Pointer", "${head}<u16>", "*u16"),
        ("Pair", "ApplyTwo<${head}>", "(u16, u8)"),
        ("Box<u16>", "ApplyOne<${head}>", "Box<u16>"),
        ("Pointer", "ApplyOne<${head}>", "*u16"),
    ] {
        let src = quoted_head(input, output);
        assert_ok(
            "higher_head",
            &format!("{src}\nfn proof(_ x: own generated::Out) -> {expected} {{ x }}"),
        );
    }
}

#[test]
fn reflected_structural_heads_require_arguments() {
    for input in ["Pointer", "Bytes"] {
        assert_err_contains(
            "structural_head",
            &quoted_head(input, "${head}"),
            "expected `*` kind",
        );
    }
}

fn generated_from_constructor(body: &str) -> String {
    r#"
use core::meta::*
use core::reflect::{self, Reflect}
pub struct Box<T = u8> { pub x: T }
pub enum E<T = u8> { A, B(T) }
pub type Pair = (u8, u16)
pub struct Gen {}
impl Generate for Gen {
    fn generate() -> Code<Item> uses (Reflect) {
        BODY
    }
}
pub mod generated with (Gen)
"#
    .replace("BODY", body)
}

#[test]
fn constructor_input_struct_value() {
    assert_err_contains(
        "struct_value",
        &generated_from_constructor(
            r#"
        let body = construct(reflect::app_head(Box<u16>), init(quote { true }))
        quote { pub fn test() -> u32 { ${body} } }
    "#,
        ),
        "fully applied",
    );
}

#[test]
fn constructor_input_tuple_value() {
    assert_err_contains(
        "tuple_value",
        &generated_from_constructor(
            r#"
        let body = construct(reflect::app_head(Pair), empty<Init>())
        quote { pub fn test() -> u32 { ${body} } }
    "#,
        ),
        "fully applied",
    );
}

#[test]
fn constructor_input_field_splice() {
    assert_err_contains(
        "field_splice",
        &generated_from_constructor(
            r#"
        let f = reflect::field(reflect::app_head(Box<u16>), 0)
        quote { pub fn test(_ b: Box<u16>) -> u16 { b.${f} } }
    "#,
        ),
        "fully applied",
    );
}

#[test]
fn constructor_input_variant_value() {
    assert_err_contains(
        "variant_value",
        &generated_from_constructor(
            r#"
        let v = reflect::variant(reflect::app_head(E<u16>), 0)
        let body = construct_variant(v, empty<Init>())
        quote { pub fn test() -> E<u16> { ${body} } }
    "#,
        ),
        "fully applied",
    );
}

#[test]
fn constructor_input_typed_values() {
    assert_ok(
        "typed_inputs",
        r#"
use core::reflect::{self, Reflect}
struct Box<T> { x: T }
fn count(_ f: Type<* -> *>) -> usize uses (Reflect) { reflect::arity(f) }
fn check() -> bool uses (Reflect) {
    let f: Type<* -> *> = Box
    reflect::arity(f) == 1 && count(f) == 1 && reflect::type_eq(reflect::app_head(Box<u16>), f)
}
const OK: bool uses (Reflect) = check()
static_assert(OK)
"#,
    );
}

#[test]
fn constructor_input_struct_pattern() {
    assert_err_contains(
        "struct_pattern",
        &generated_from_constructor(
            r#"
        let head = reflect::app_head(Box<u16>)
        with_type_pat<Item>(head, BindMode::Own, |pat, scope| {
            quote { pub fn test(_ b: Box<u16>) { let ${pat} = b } }
        })
    "#,
        ),
        "fully applied",
    );
}

#[test]
fn constructor_input_variant_pattern() {
    assert_err_contains(
        "variant_pattern",
        &generated_from_constructor(
            r#"
        let v = reflect::variant(reflect::app_head(E<u16>), 0)
        with_variant_pat<Item>(v, BindMode::Own, |pat, scope| {
            quote { pub fn test(_ e: E<u16>) -> bool { match e { ${pat} => true, _ => false } } }
        })
    "#,
        ),
        "fully applied",
    );
}

#[test]
fn typed_constructor_in_ordinary_call() {
    assert_err_contains(
        "ordinary_typed",
        r#"
fn plain(_ t: Type) -> Type { t }
fn leak(_ f: Type<* -> *>) -> Type { plain(f) }
"#,
        "type mismatch",
    );
}

#[test]
fn reflection_converts_only_the_result_of_its_operand() {
    assert_ok(
        "reflected_result",
        r#"
use core::reflect::{self, Reflect}
pub struct Box<T> { pub value: T }
pub struct Pair<A, B> { pub first: A, pub second: B }
fn inspect(_ f: Type<* -> *>, _ choose: bool) -> bool uses (r: Reflect) {
    reflect::field_count(f) == 1
        && reflect::arity({ f }) == 1
        && r.type_eq({ f }, Box)
        && reflect::type_eq(if choose { f } else { Box }, f)
        && reflect::type_eq({ (u8, bool) }, (u8, bool))
}
const OK: bool uses (Reflect) = inspect(Box, true) && inspect(Box, false)
const PARTIAL: usize uses (Reflect) = reflect::field_count(Pair<u8>)
static_assert(OK)
static_assert(PARTIAL == 2)
"#,
    );
    assert_err_contains(
        "nested_ordinary_call",
        r#"
use core::reflect::{self, Reflect}
fn plain(_ t: Type) -> Type { t }
fn wrong(_ f: Type<* -> *>) -> usize uses (Reflect) {
    reflect::arity({ plain(f) })
}
"#,
        "type mismatch",
    );
}

#[test]
fn named_reflection_methods_take_the_same_constructors_as_free_functions() {
    assert_ok(
        "reflect_method",
        r#"
use core::reflect::{self, Reflect}
pub struct Box<T> { pub value: T }
fn inspect() -> bool uses (r: Reflect) {
    let head: Type<* -> *> = Box
    r.field_count(Box) == 1
        && r.field_count(head) == reflect::field_count(Box)
        && r.type_eq(Box, head)
        && r.type_eq(head, Box)
}
const OK: bool uses (Reflect) = inspect()
static_assert(OK)
"#,
    );
    assert_err_contains(
        "ordinary_method",
        r#"
struct Box<T> { pub value: T }
struct Dummy {}
impl Dummy {
    fn field_count(self, _ t: Type) -> usize { 1 }
}
fn wrong() -> usize { Dummy {}.field_count(Box) }
"#,
        "type mismatch",
    );
}

#[test]
fn partial_nominal_head_field_reflection() {
    assert_ok(
        "partial_nominal_field",
        r#"
use core::reflect::{self, Reflect}
pub struct Pair<A, B> { pub first: A, pub second: B }
const FIRST_IS_U8: bool uses (Reflect) = reflect::type_eq(reflect::field_type(Pair<u8>, 0), u8)
const SECOND_IS_B: bool uses (Reflect) = reflect::type_eq(reflect::field_type(Pair<u8>, 1), reflect::parameter(Pair, 1))
static_assert(FIRST_IS_U8)
static_assert(SECOND_IS_B)
"#,
    );
}

#[test]
fn constructor_delegation_does_not_extend_to_its_application() {
    assert_ok(
        "constructor_delegation",
        r#"
use core::derive::Derive
use core::meta::{Code, Item}
use core::reflect::{self, Reflect}
pub trait Inspect where Self: * -> * { const SEEN: usize }
pub struct Probe {}
pub struct Witness<A> {}
mod inner {
    use super::{Witness, Inspect, Probe}
    pub struct Subject<T> { pub witness: Witness<Subject<T>>, secret: T }
    impl Inspect for Subject with (Probe)
}
impl Derive<trait Inspect> for Probe {
    fn derive(_ subject: Type) -> Code<Item> uses (Reflect) {
        let field = reflect::field_type(subject, 0)
        let applied = reflect::app_arg(field, 0)
        core::assert(reflect::arity(subject) == 1)
        core::assert(reflect::arity(applied) == 0)
        core::assert(!reflect::type_eq(applied, subject))
        core::assert(reflect::field_count(subject) == 2)
        let count = reflect::field_count(applied)
        quote { const SEEN: usize = ${count} }
    }
}
static_assert(inner::Subject::SEEN == 1)
"#,
    );
}

#[test]
fn opening_a_partial_head_uses_declaration_parameter_identity() {
    assert_ok(
        "partial_formal_identity",
        r#"
use core::meta::{Code, Generate, Item}
use core::reflect::{self, Reflect}

pub struct Hold<F: * -> *> {}
pub struct Pair<A, B> {
    pub first: A,
    pub second: B,
    pub nested: Hold<Pair<B>>,
}

pub struct Make {}
impl Generate for Make {
    fn generate() -> Code<Item> uses (Reflect) {
        let nested = reflect::app_arg(reflect::field_type(Pair<u8>, 2), 0)
        let b = reflect::parameter(Pair, 1)
        core::assert(reflect::type_eq(reflect::app_arg(nested, 0), b))
        core::assert(reflect::type_eq(reflect::field_type(nested, 0), b))
        core::assert(reflect::type_eq(reflect::field_type(nested, 1), b))

        let concrete = reflect::app_arg(reflect::field_type(Pair<u8, bool>, 2), 0)
        quote { pub type Applied = ${concrete}<u16> }
    }
}
pub mod generated with (Make)
fn check(_ pair: own generated::Applied) -> Pair<bool, u16> { pair }
"#,
    );
}

#[test]
fn completed_type_arguments_do_not_reopen_a_constructor() {
    assert_err_contains(
        "saturated_pair",
        r#"
struct Pair<A, B> {}
fn bad() {
    let head: Type<* -> *> = Pair<u8, bool>
}
"#,
        "type mismatch",
    );

    assert_err_contains(
        "defaulted_pair",
        r#"
struct Pair<A, B = u16> {}
fn bad() {
    let head: Type<* -> *> = Pair<u8>
}
"#,
        "type mismatch",
    );
}

#[test]
fn quoted_type_head_infers_an_identifier_for_a_generic_name() {
    assert_ok(
        "inferred_name",
        r#"
use core::meta::{Code, Generate, Ident, Item, ident_of}
use core::reflect::Reflect
trait MakeName {
    fn make() -> Self
}
impl MakeName for Ident {
    fn make() -> Self { ident_of([66, 111, 120]) }
}
impl MakeName for bool {
    fn make() -> Self { true }
}
fn name<T: MakeName>() -> T { T::make() }
pub struct Provider {}
impl Generate for Provider {
    fn generate() -> Code<Item> uses (Reflect) {
        quote {
            pub struct Box<T> {}
            pub type Alias = ${name()}<u8>
        }
    }
}
pub mod generated with (Provider)
fn same(_ x: own generated::Alias) -> generated::Box<u8> { x }
"#,
    );
}

#[test]
fn spliced_constructor_expression_keeps_its_supplied_arguments() {
    assert_ok(
        "spliced_arity",
        r#"
use core::reflect::{self, Reflect}
use core::meta::{Code, Generate, Item}
pub struct Pair<A, B> {}
pub struct Provider {}
impl Generate for Provider {
    fn generate() -> Code<Item> uses (Reflect) {
        let p: Type<* -> *> = Pair<u8>
        core::assert(reflect::arity(p) == 1)
        quote {
            pub fn arity() -> usize uses (Reflect) {
                reflect::arity(${p})
            }
        }
    }
}
pub mod generated with (Provider)
const N: usize uses (Reflect) = generated::arity()
static_assert(N == 1)
"#,
    );
}

#[test]
fn partial_nominal_head_quote_application() {
    assert_ok(
        "partial_nominal_quote",
        r#"
use core::meta::{Code, Generate, Item}
use core::reflect::{self, Reflect}
pub struct Pair<A, B> {}
pub type WithFirst = Pair<u8>
pub mod defs { pub struct Pair<A, B> {} }
pub struct Wrap<F: * -> *> {}
pub struct Make {}
impl Generate for Make {
    fn generate() -> Code<Item> uses (Reflect) {
        let head: Type<* -> *> = Pair<u8>
        let qualified: Type<* -> *> = defs::Pair<u8>
        let aliased: Type<* -> *> = WithFirst
        let reflected = reflect::app_arg(Wrap<Pair<u8>>, 0)
        quote {
            pub type FromTypedHead = ${head}<bool>
            pub type FromQualifiedHead = ${qualified}<bool>
            pub type FromAlias = ${aliased}<bool>
            pub type FromAppArg = ${reflected}<bool>
        }
    }
}
pub mod generated with (Make)
fn from_typed_head(_ v: own generated::FromTypedHead) -> Pair<u8, bool> { v }
fn from_qualified_head(_ v: own generated::FromQualifiedHead) -> defs::Pair<u8, bool> { v }
fn from_alias(_ v: own generated::FromAlias) -> Pair<u8, bool> { v }
fn from_app_arg(_ v: own generated::FromAppArg) -> Pair<u8, bool> { v }
"#,
    );
}

#[test]
fn alias_targets_distinguish_captured_names_from_type_values() {
    let source = r#"
use core::meta::{Code, Generate, Item, Ty}
use core::reflect::Reflect

pub struct Pair<A> {}
pub type Apply<G: * -> *> = G<u8>
pub struct Make<F: * -> *> {}
impl<F: * -> *> Generate for Make<F> {
    fn generate() -> Code<Item> uses (Reflect) {
        let part: Code<Ty> = quote type { F }
        quote {
            pub type Direct = F
            pub type Nested = ${part}
        }
    }
}
pub mod generated with (Make<Pair>)
fn direct(_ x: own Apply<generated::Direct>) -> Pair<u8> { x }
fn nested(_ x: own Apply<generated::Nested>) -> Pair<u8> { x }
"#;
    assert_ok("captured_alias_target", source);
    // The fragment preserves whether its root is a written name or a type value.
    assert_err_contains(
        "spliced_alias_target",
        &source.replace("quote type { F }", "quote type { ${F} }"),
        "expected `*` kind",
    );
}

#[test]
fn written_aliases_can_partially_apply_a_spliced_head() {
    let source = r#"
use core::meta::{Code, Generate, Item}
use core::reflect::{self, Reflect}
pub struct Triple<A, B, C> {}
pub struct Hold<F: * -> * -> *> {}
pub type Written = Triple<u8>
pub type Apply<F: * -> *> = F<u16>
pub type Pair = (u8, bool)
pub struct Make {}
impl Generate for Make {
    fn generate() -> Code<Item> uses (Reflect) {
        let head = reflect::app_head(Triple<u8, bool, u256>)
        let partial: Type<* -> * -> *> = Triple<u8>
        let tuple = reflect::app_head(Pair)
        quote {
            pub type First = ${head}<u8>
            pub type Continued = ${partial}<bool>
            pub type TupleFirst = ${tuple}<u8>
        }
    }
}
pub mod generated with (Make)
"#;
    assert_ok(
        "partial_head_alias",
        &format!(
            r#"{source}
fn first(_ x: own Hold<generated::First>) -> Hold<Written> {{ x }}
fn next(_ x: own Apply<generated::Continued>) -> Triple<u8, bool, u16> {{ x }}
fn pair(_ x: Apply<generated::TupleFirst>) -> (u8, u16) {{ x }}
"#
        ),
    );

    // A previously captured argument alone is not a new application.
    assert_err_contains(
        "captured_prefix_as_whole_target",
        &source.replace("${partial}<bool>", "${partial}"),
        "expected `*` kind",
    );
}

#[test]
fn generated_const_domains_after_generation() {
    for (goal, mismatch) in [
        ("SameDomain<Left, Right>", "2-0012"),
        ("Family<trait SameDomain<Left, Right>>", "3-0001"),
    ] {
        let source = r#"
use core::meta::{Code, Generate, Item}
use core::reflect::Reflect
pub struct Maker {}
impl Generate for Maker {
    fn generate() -> Code<Item> uses (Reflect) {
        quote { pub type Count = DOMAIN }
    }
}
pub mod generated with (Maker)
pub struct Left<const N: generated::Count> {}
pub struct Right<const N: usize> {}
pub trait Family<P: * -> Constraint> {}
pub trait SameDomain<kind K, A: (K), B: (K)> {}
pub struct V {}
impl GOAL for V {}
"#
        .replace("GOAL", goal);
        assert_ok("settled_domain", &source.replace("DOMAIN", "usize"));
        assert_err_contains(
            "settled_mismatch",
            &source.replace("DOMAIN", "u32"),
            mismatch,
        );
    }
}

#[test]
fn applied_owner_rejects_wrong_head_and_field_handles() {
    assert_err_contains(
        "applied_owner_head",
        &generated_from_constructor(
            r#"
        let body = construct_applied(Box<u16>, quote type { u8 }, init(quote { 1 }))
        quote { pub fn test() -> Box<u16> { ${body} } }
    "#,
        ),
        "expected a unary struct constructor",
    );

    for (case, field_expr) in [
        ("other_field_owner", "reflect::field(Pair, 0)"),
        ("applied_field_owner", "reflect::field(Box<u16>, 0)"),
    ] {
        let body = r#"
        let head = reflect::app_head(Box<u16>)
        let field = FIELD_EXPR
        with_applied_type_pat<Item>(head, quote type { u16 }, BindMode::Own, |pat: Code<Pat>, scope: PatScope| {
            let value = scope.field(field)
            quote {
                pub fn test(_ b: Box<u16>) -> u16 {
                    let ${pat} = b
                    ${value}
                }
            }
        })
    "#
        .replace("FIELD_EXPR", field_expr);
        assert_err_contains(
            case,
            &generated_from_constructor(&body),
            "field handle does not belong to this pattern scope",
        );
    }

    let source = generated_from_constructor(
        r#"
        let head = reflect::app_head(hidden::Secret<u16>)
        with_applied_type_pat<Item>(head, quote type { u16 }, BindMode::Own, |pat: Code<Pat>, scope: PatScope| {
            quote { pub fn test(_ value: hidden::Secret<u16>) { let ${pat} = value } }
        })
    "#,
    )
    .replace(
        "pub mod generated with (Gen)",
        "mod hidden { pub struct Secret<T> { pub visible: T, hidden: T } }\npub mod generated with (Gen)",
    );
    assert_err_contains(
        "applied_owner_visibility",
        &source,
        "cannot construct or destructure a struct with inaccessible fields",
    );
}

#[test]
fn only_core_applied_owners_accept_an_opaque_constructor() {
    for name in ["construct_applied", "with_applied_type_pat"] {
        let src = format!(
            "fn {name}(_ t: Type) -> Type {{ t }}\nfn leak(_ f: Type<* -> *>) -> Type {{ {name}(f) }}"
        );
        assert_err_contains(name, &src, "type mismatch");
    }
}

#[test]
fn partially_applied_binary_owner_constructs_and_projects_fields() {
    let source = r#"
use core::meta::*
use core::reflect::{self, Reflect}

pub struct Pair<A, B> {
    pub first: A,
    pub second: B,
}

pub struct Gen {}

impl Generate for Gen {
    fn generate() -> Code<Item> uses (Reflect) {
        let head: Type<* -> *> = Pair<u8>
        let last = quote type { bool }
        let first_field = reflect::field(head, 0)
        let second_field = reflect::field(head, 1)
        let values = append<Init>(init(quote { 37 }), init(quote { true }))
        let value = construct_applied(head, last, values)
        let inspect = with_applied_type_pat<Item>(head, last, BindMode::Own, |pat: Code<Pat>, scope: PatScope| {
            let first = scope.field(first_field)
            let second = scope.field(second_field)
            quote {
                pub const fn fields_match(_ pair: Pair<u8, bool>) -> bool {
                    let ${pat} = pair
                    let first: u8 = ${first}
                    let second: bool = ${second}
                    first == 37 && second
                }
            }
        })
        quote {
            pub const fn make() -> Pair<u8, bool> { ${value} }
            ${inspect}
        }
    }
}

pub mod generated with (Gen)

static_assert(generated::fields_match(generated::make()))
"#;
    assert_ok("partially_applied_binary_owner", source);
}

#[test]
fn phantom_applied_owner_keeps_its_type_argument() {
    let source = r#"
use core::meta::*
use core::reflect::{self, Reflect}

pub struct Token<A> { pub flag: bool }
pub struct Gen {}

impl Generate for Gen {
    fn generate() -> Code<Item> uses (Reflect) {
        let head = reflect::app_head(Token<u16>)
        let field = reflect::field(head, 0)
        let t = ident_of("T")
        let u = ident_of("U")
        let input = quote type { ${t} }
        let output = quote type { ${u} }
        with_applied_type_pat<Item>(head, input, BindMode::Own, |pat: Code<Pat>, scope: PatScope| {
            let flag = scope.field(field)
            let result = construct_applied(head, output, init(quote { ${flag} }))
            quote {
                pub fn change<T, U>(_ input: own Token<T>) -> Token<U> {
                    let ${pat} = input
                    ${result}
                }
            }
        })
    }
}
pub mod generated with (Gen)
fn call(_ x: own Token<u8>) -> Token<bool> { generated::change<u8, bool>(x) }
"#;
    assert_ok("phantom_applied_owner", source);

    let wrong_construct = source.replace(
        "construct_applied(head, output,",
        "construct_applied(head, input,",
    );
    assert_err_contains(
        "phantom_wrong_construct",
        &wrong_construct,
        "expected `Token<U>`, but `Token<T>` is given",
    );

    let wrong_pattern = source.replace(
        "with_applied_type_pat<Item>(head, input,",
        "with_applied_type_pat<Item>(head, output,",
    );
    assert_err_contains(
        "phantom_wrong_pattern",
        &wrong_pattern,
        "expected `Token<T>`, but `Token<U>` is given",
    );
}

#[test]
fn all_fields_visible_checks_constructors_visibility_and_shapes() {
    assert_ok(
        "all_fields_visible_shapes",
        r#"
use core::reflect::{self, Reflect}

pub struct Visible<T> { pub value: T, pub tag: u8 }
pub struct Both<A, B> { pub first: A, pub second: B }
mod hidden { pub struct Secret<T> { pub value: T, secret: u8 } }
pub type Pair = (u8, u16)
pub enum Choice { Empty, One(u8) }

const VISIBLE: bool uses (Reflect) = reflect::all_fields_visible(Visible)
const FULL: bool uses (Reflect) = reflect::all_fields_visible(Both<u8, bool>)
const PARTIAL: bool uses (Reflect) = reflect::all_fields_visible(Both<u8>)
const SECRET: bool uses (Reflect) = reflect::all_fields_visible(hidden::Secret)
const TUPLE: bool uses (Reflect) = reflect::all_fields_visible(Pair)
const ENUM: bool uses (Reflect) = reflect::all_fields_visible(Choice)

static_assert(VISIBLE)
static_assert(FULL && PARTIAL)
static_assert(!SECRET)
static_assert(TUPLE)
static_assert(!ENUM)
"#,
    );
    assert_err_contains(
        "binary_field_owner",
        r#"
use core::reflect::{self, Reflect}
pub struct Pair<A, B> { pub first: A, pub second: B }
const V: bool uses (Reflect) = reflect::all_fields_visible(reflect::app_head(Pair<u8, bool>))
static_assert(V)
"#,
        "expected a type or unary type constructor",
    );
}

#[test]
fn all_fields_visible_uses_request_visibility_only_for_the_derive_subject() {
    assert_ok(
        "all_fields_visible_subject",
        r#"
use core::derive::Derive
use core::meta::*
use core::reflect::{self, Reflect}

pub trait Report where Self: * -> * {
    const CHECKED: bool
    fn read(_ input: own Self<u8>) -> u8
}
pub struct Inspect {}
pub struct Witness<A> {}

mod hidden {
    use super::{Inspect, Report, Witness}
    pub struct Subject<T> { pub witness: Witness<Subject<T>>, secret: T }
    pub struct Neighbor<T> { secret: T }
    impl Report for Subject with (Inspect)
}

impl Derive<trait Report> for Inspect {
    fn derive(_ subject: Type) -> Code<Item> uses (Reflect) {
        let sees_subject = reflect::all_fields_visible(subject)
        let witness = reflect::field_type(subject, 0)
        let applied_subject = reflect::app_arg(witness, 0)
        let sees_applied_subject = reflect::all_fields_visible(applied_subject)
        let sees_neighbor = reflect::all_fields_visible(hidden::Neighbor)
        let checked = sees_subject && !sees_applied_subject && !sees_neighbor
        let secret = reflect::field(subject, 1)
        with_applied_type_pat<Item>(subject, quote type { u8 }, BindMode::Own, |pat: Code<Pat>, scope: PatScope| {
            let value = scope.field(secret)
            quote {
                const CHECKED: bool = ${checked}
                fn read(_ input: own Self<u8>) -> u8 {
                    let ${pat} = input
                    ${value}
                }
            }
        })
    }
}
static_assert(hidden::Subject::CHECKED)
"#,
    );
}

#[test]
fn generated_domain_preserves_constructor_identity() {
    let template = r#"
use core::meta::{Code, Generate, Item}
use core::reflect::Reflect
pub struct Maker {}
impl Generate for Maker {
    fn generate() -> Code<Item> uses (Reflect) {
        quote { pub type Count = usize }
    }
}
pub mod generated with (Maker)
pub struct Left<const N: generated::Count> {}
pub struct Right<const N: usize> {}
pub trait Poly<kind K, A: (K)> { const TAG: usize }
pub struct V {}
IMPLS
pub struct Probe {}
impl Generate for Probe {
    fn generate() -> Code<Item> uses (Reflect) {
        let tag = <V as Poly<HEAD>>::TAG
        quote { pub const TAG: usize = ${tag} }
    }
}
pub mod probe with (Probe)
static_assert(probe::TAG == EXPECTED)
static_assert(<V as Poly<Left>>::TAG == 11)
"#;
    let left = "impl Poly<Left> for V { const TAG: usize = 11 }";
    let right = "impl Poly<Right> for V { const TAG: usize = 22 }";
    let lookup = |head: &str, tag: &str, impls: &str| {
        template
            .replace("IMPLS", impls)
            .replace("HEAD", head)
            .replace("EXPECTED", tag)
    };
    let both = format!("{left}\n{right}");
    assert_ok("left_first", &lookup("Right", "22", &both));
    assert_ok(
        "right_first",
        &lookup("Right", "22", &format!("{right}\n{left}")),
    );

    let (failed, pending) = check_single_file("lookup_left", &lookup("Left", "11", &both));
    assert!(
        failed && pending.contains("19-0000") && pending.contains("generated modules are pending"),
        "{pending}"
    );
    let (failed, missing) = check_single_file("missing_right", &lookup("Right", "22", left));
    assert!(
        failed
            && missing.contains("6-0003")
            && missing.contains("Poly")
            && !missing.contains("pending"),
        "{missing}"
    );
}
