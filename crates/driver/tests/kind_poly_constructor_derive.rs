//! Integration tests for kind-polymorphic trait parameters, unary constructor
//! reflection, higher-kinded quotation, and derive-body trust evidence.

use std::collections::BTreeSet;

use common::{
    InputDb,
    diagnostics::{CompleteDiagnostic, Severity},
    generation::RequestKind,
    stdlib::is_embedded_builtin,
};
use fe_driver::DriverDataBase;
use hir::{
    analysis::{analysis_pass::GenerationDiag, diagnostics::DiagnosticVoucher},
    core::generation::{RequestSlot, eval_derive_body, ingot_generation_diagnostics},
};
use url::Url;

fn check_single_file(name: &str, src: &str) -> (bool, String) {
    let mut db = DriverDataBase::default();
    let url = Url::parse(&format!("file:///{name}.fe")).expect("valid file url");
    let file = db.workspace().touch(&mut db, url, Some(src.to_string()));
    let top_mod = db.top_mod(file);
    let mut diags: Vec<CompleteDiagnostic> = Vec::new();
    if let Some(ingot) = file.containing_ingot(&db) {
        diags.extend(
            ingot_generation_diagnostics(&db, ingot)
                .iter()
                .map(|d| GenerationDiag(d.clone()).to_complete(&db)),
        );
    }
    let hir_diags = db.run_on_top_mod(top_mod);
    let has_errors = !diags.is_empty() || hir_diags.has_errors(&db);
    let mut formatted = db.format_complete_diagnostics(&diags);
    if !hir_diags.is_empty() {
        if !formatted.is_empty() {
            formatted.push('\n');
        }
        formatted.push_str(&hir_diags.format_diags(&db));
    }
    (has_errors, formatted)
}

fn assert_ok(name: &str, src: &str) {
    let (has_errors, formatted) = check_single_file(name, src);
    assert!(
        !has_errors,
        "expected `{name}` to succeed, got:\n{formatted}"
    );
}

fn assert_err_contains(name: &str, src: &str, needle: &str) {
    let (has_errors, formatted) = check_single_file(name, src);
    assert!(
        has_errors,
        "expected `{name}` to fail with `{needle}`, but it succeeded"
    );
    assert!(
        formatted.contains(needle),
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
                    .map(|d| GenerationDiag(d.clone()).to_complete(db)),
            );
        }
    }
    let mut seen = BTreeSet::new();
    let mut out = Vec::new();
    collect(db, root_url, &mut seen, &mut out);
    out
}

// ============================================================================
// Group 1: Twelve Kind-Polymorphic Trait Twins
// ============================================================================

#[test]
fn kind_twin_01_both_v_headers_and_callers() {
    let poly = r#"
trait Show {}
trait Sizing where Self: * -> * {}
trait D<kind K, P: K -> Constraint> {
    fn tag() -> u256
}
struct V {}

impl D<trait Show> for V {
    fn tag() -> u256 { 1 }
}

impl D<trait Sizing> for V {
    fn tag() -> u256 { 2 }
}

fn call_show() -> u256 { <V as D<trait Show>>::tag() }
fn call_sizing() -> u256 { <V as D<trait Sizing>>::tag() }
static_assert(call_show() == 1)
static_assert(call_sizing() == 2)
"#;
    let mono = r#"
trait Show {}
trait Sizing where Self: * -> * {}
trait Ground<P: * -> Constraint> {
    fn tag() -> u256
}
trait Unary<P: (* -> *) -> Constraint> {
    fn tag() -> u256
}
struct V {}

impl Ground<trait Show> for V {
    fn tag() -> u256 { 1 }
}

impl Unary<trait Sizing> for V {
    fn tag() -> u256 { 2 }
}

fn call_show() -> u256 { <V as Ground<trait Show>>::tag() }
fn call_sizing() -> u256 { <V as Unary<trait Sizing>>::tag() }
static_assert(call_show() == 1)
static_assert(call_sizing() == 2)
"#;
    assert_ok("twin01_poly", poly);
    assert_ok("twin01_mono", mono);
}

#[test]
fn kind_twin_02_forward_blanket_at_both_kinds() {
    let poly = r#"
trait Show {}
trait Sizing where Self: * -> * {}
trait D<kind K, P: K -> Constraint> {
    fn code() -> u256
}
struct Forward {}

impl<kind K, P: K -> Constraint> D<P> for Forward {
    fn code() -> u256 { 7 }
}

static_assert(<Forward as D<trait Show>>::code() == 7)
static_assert(<Forward as D<trait Sizing>>::code() == 7)
"#;
    let mono = r#"
trait Show {}
trait Sizing where Self: * -> * {}
trait Ground<P: * -> Constraint> {
    fn code() -> u256
}
trait Unary<P: (* -> *) -> Constraint> {
    fn code() -> u256
}
struct Forward {}

impl<P: * -> Constraint> Ground<P> for Forward {
    fn code() -> u256 { 7 }
}

impl<P: (* -> *) -> Constraint> Unary<P> for Forward {
    fn code() -> u256 { 7 }
}

static_assert(<Forward as Ground<trait Show>>::code() == 7)
static_assert(<Forward as Unary<trait Sizing>>::code() == 7)
"#;
    assert_ok("twin02_poly", poly);
    assert_ok("twin02_mono", mono);
}

#[test]
fn kind_twin_03_both_shared_and_distinct_kind_binders() {
    let shared_ok = r#"
trait Show {}
trait Show2 {}
trait Both<kind K, P: K -> Constraint, Q: K -> Constraint> {}
struct V {}
impl Both<trait Show, trait Show2> for V {}
"#;
    assert_ok("twin03_shared_ok", shared_ok);

    let mismatch_ab = r#"
trait Show {}
trait Sizing where Self: * -> * {}
trait Both<kind K, P: K -> Constraint, Q: K -> Constraint> {}
struct V {}
impl Both<trait Show, trait Sizing> for V {}
"#;
    assert_err_contains("twin03_mismatch_ab", mismatch_ab, "2-0012");

    let mismatch_ba = r#"
trait Show {}
trait Sizing where Self: * -> * {}
trait Both<kind K, P: K -> Constraint, Q: K -> Constraint> {}
struct V {}
impl Both<trait Sizing, trait Show> for V {}
"#;
    assert_err_contains("twin03_mismatch_ba", mismatch_ba, "2-0012");

    let distinct_ok = r#"
trait Show {}
trait Sizing where Self: * -> * {}
trait Mixed<kind K, kind L, P: K -> Constraint, Q: L -> Constraint> {}
struct V {}
impl Mixed<trait Show, trait Sizing> for V {}
"#;
    assert_ok("twin03_distinct_ok", distinct_ok);
}

#[test]
fn kind_twin_04_sizing_on_duo_vs_duo_u8() {
    let ok_src = r#"
trait Sizing where Self: * -> * {
    const N: usize
}
struct Duo<A> {
    pub a: A,
    pub b: A,
}
impl Sizing for Duo {
    const N: usize = 2
}
static_assert(Duo::N == 2)
"#;
    assert_ok("twin04_duo_ok", ok_src);

    let bad_src = r#"
trait Sizing where Self: * -> * {
    const N: usize
}
struct Duo<A> {
    pub a: A,
    pub b: A,
}
impl Sizing for Duo<u8> {
    const N: usize = 2
}
"#;
    assert_err_contains("twin04_duo_u8_err", bad_src, "6-0002");
}

#[test]
fn kind_twin_05_chained_app_alias_and_projection() {
    let ok_src = r#"
trait Sizing where Self: * -> * {
    const N: usize
}
struct Duo<A> {
    pub a: A,
    pub b: A,
}
type MyDuo = Duo
impl Sizing for MyDuo {
    const N: usize = 2
}
trait D<kind K, P: K -> Constraint> {
    type Tag
}
struct V {}
impl D<trait Sizing> for V {
    type Tag = u32
}
fn use_it() -> u32 {
    let x: <V as D<trait Sizing>>::Tag = 5
    x
}
static_assert(MyDuo::N == 2)
static_assert(use_it() == 5)
"#;
    assert_ok("twin05_ok", ok_src);

    let surplus_arg = r#"
trait Show {}
trait D<kind K, P: K -> Constraint> {}
struct V {}
impl D<u8, trait Show> for V {}
"#;
    assert_err_contains("twin05_surplus", surplus_arg, "expected");
}

#[test]
fn kind_twin_06_generic_method_using_outer_k() {
    let ok_src = r#"
trait Sizing where Self: * -> * {}
trait Apply<kind K, P: K -> Constraint> {
    fn probe<X: (K)>() -> u256
}
struct Duo<A> { pub a: A, pub b: A }
struct V {}
impl Apply<trait Sizing> for V {
    fn probe<X: * -> *>() -> u256 { 9 }
}
static_assert(<V as Apply<trait Sizing>>::probe<Duo>() == 9)
"#;
    assert_ok("twin06_ok", ok_src);

    let bad_impl_kind = r#"
trait Sizing where Self: * -> * {}
trait Apply<kind K, P: K -> Constraint> {
    fn probe<X: (K)>() -> u256
}
struct V {}
impl Apply<trait Sizing> for V {
    fn probe<X>() -> u256 { 9 }
}
"#;
    assert_err_contains("twin06_bad_kind", bad_impl_kind, "kind");
}

#[test]
fn kind_twin_07_const_domain_arrow_alias_and_mismatch() {
    let ok_src = r#"
type Count = usize
struct VecAlias<const N: Count> {}
struct VecUsize<const N: usize> {}
trait SameDomain<kind K, A: (K), B: (K)> {}
struct V {}
impl SameDomain<VecAlias, VecUsize> for V {}
"#;
    assert_ok("twin07_ok", ok_src);

    let mismatch_int = r#"
struct VecUsize<const N: usize> {}
struct VecU32<const N: u32> {}
trait SameDomain<kind K, A: (K), B: (K)> {}
struct V {}
impl SameDomain<VecUsize, VecU32> for V {}
"#;
    assert_err_contains("twin07_mismatch_int", mismatch_int, "2-0012");

    let mismatch_type = r#"
struct VecUsize<const N: usize> {}
struct Unary<T> { pub x: T }
trait SameDomain<kind K, A: (K), B: (K)> {}
struct V {}
impl SameDomain<VecUsize, Unary> for V {}
"#;
    assert_err_contains("twin07_mismatch_type", mismatch_type, "2-0012");
}

#[test]
fn kind_twin_08_shape_inferred_does_not_convert_tuple() {
    let declared_shape = r#"
trait HasShape<shape S> {}
struct V {}
impl HasShape<(u8, u16)> for V {}
"#;
    assert_ok("twin08_declared_shape", declared_shape);

    let inferred_shape_ab = r#"
trait PairKind<kind K, A: (K), B: (K)> {}
struct V {}
fn bad<shape S, T: PairKind<S, (u8, u16)>>() {}
"#;
    assert_err_contains("twin08_inferred_ab", inferred_shape_ab, "2-0012");

    let inferred_shape_ba = r#"
trait PairKind<kind K, A: (K), B: (K)> {}
struct V {}
fn bad<shape S, T: PairKind<(u8, u16), S>>() {}
"#;
    assert_err_contains("twin08_inferred_ba", inferred_shape_ba, "2-0012");
}

#[test]
fn kind_twin_09_omitted_and_explicit_family_default() {
    let src = r#"
trait D<kind K, P: K -> Constraint> {
    fn id() -> u256
}
trait WithDef<T = u8> {}
struct V {}
impl D<trait WithDef> for V {
    fn id() -> u256 { 11 }
}
static_assert(<V as D<trait WithDef>>::id() == 11)
"#;
    assert_ok("twin09_family_default", src);
}

#[test]
fn kind_twin_10_overlap_blanket_plus_concrete_and_duplicates() {
    let blanket_and_concrete = r#"
trait Show {}
trait D<kind K, P: K -> Constraint> {}
struct V {}
impl<kind K, P: K -> Constraint> D<P> for V {}
impl D<trait Show> for V {}
"#;
    assert_err_contains("twin10_blanket_concrete", blanket_and_concrete, "conflict");

    let duplicate_concrete = r#"
trait Sizing where Self: * -> * {}
trait D<kind K, P: K -> Constraint> {}
struct V {}
impl D<trait Sizing> for V {}
impl D<trait Sizing> for V {}
"#;
    assert_err_contains("twin10_duplicate_concrete", duplicate_concrete, "conflict");
}

#[test]
fn kind_twin_11_unused_duplicate_reserved_and_cyclic_kind_errors() {
    let unused_k = r#"
trait Bad<kind K, T> {}
"#;
    assert_err_contains("twin11_unused", unused_k, "kind");

    let duplicate_k = r#"
trait Bad<kind K, kind K, P: K -> Constraint> {}
"#;
    assert_err_contains("twin11_dup", duplicate_k, "kind");

    let reserved_k = r#"
trait Bad<kind shape, P: shape -> Constraint> {}
"#;
    assert_err_contains("twin11_reserved", reserved_k, "kind");

    let self_var_k = r#"
trait Bad<kind K, P: K -> Constraint> where Self: (K) {}
"#;
    assert_err_contains("twin11_self_var", self_var_k, "kind");

    let cyclic_k = r#"
trait Cycle<kind K, A: (K), B: K -> *> {}
struct Wrap<T> { pub x: T }
struct V {}
impl Cycle<Wrap, Wrap> for V {}
"#;
    assert_err_contains("twin11_cyclic", cyclic_k, "2-0012");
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

fn id<kind>(_ x: kind) -> kind {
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

// ============================================================================
// Group 2: Unary Constructor Reflection & Paired Oracle
// ============================================================================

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
        let fc = reflect::field_count(subject)
        var pc: usize = 0
        var i: usize = 0
        while i < fc {
            let f = reflect::field(subject, i)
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

// ============================================================================
// Group 3: Higher-Kinded Quotation (`Repr`, `Comp`, Unary `O`) & Refusals
// ============================================================================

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
            let f: Type = Par1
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
    assert_err_contains("refusal_loop", &loop_src, "recursive");

    let empty_src = format!("{base}\nimpl ShapeCheck for Empty with (ShapeProv)\n");
    assert_err_contains(
        "refusal_empty",
        &empty_src,
        "empty container shape is unsupported",
    );
}

// ============================================================================
// Group 4: Three-Package UnsafeTrust & eval_derive_body EvalEvidence
// ============================================================================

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
fn eval_derive_body_persists_reflected_and_impl_ingots_and_enforces_ctfe_trust() {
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
pub trait Flag {}

pub struct Foreign {
    pub x: u256,
}

impl Flag for Foreign {}

pub fn unsafe_const() -> usize {
    unsafe { 4 }
}
"#,
    )
    .unwrap();

    // Part A: eval_derive_body persists reflected_ingots and impl_ingots.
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
use core::reflect::{self, Reflect}
use u::{Flag, Foreign}

pub trait Check {
    const OK: bool
}

pub struct P {}

impl Derive<trait Check> for P {
    fn derive(_ subject: Type) -> Code<Item> uses (Reflect) {
        let _ = subject
        let has = reflect::implements<trait Flag>(Foreign)
        quote {
            const OK: bool = ${has}
        }
    }
}

pub struct Local {}
impl Check for Local with (P)
static_assert(Local::OK)
"#,
    )
    .unwrap();

    let u_url = Url::from_directory_path(&u_dir).unwrap();
    let app_url = Url::from_directory_path(&app_dir).unwrap();
    let mut db = DriverDataBase::default();
    assert!(!fe_driver::init_ingot(&mut db, &app_url));
    let gen_diags = ingot_gen_diags(&db, &app_url);
    assert!(
        gen_diags.is_empty(),
        "unexpected generation diags:\n{}",
        db.format_complete_diagnostics(&gen_diags)
    );
    let app_ingot = db
        .workspace()
        .containing_ingot(&db, app_url.clone())
        .unwrap();
    let lib_file = app_ingot.root_file(&db).expect("root file");
    let slot = RequestSlot {
        file: lib_file,
        kind: RequestKind::Derive,
        ordinal: 0,
    };
    let hir::core::generation::RequestEvalOutcome::Ok(body) =
        eval_derive_body(&db, app_ingot, slot)
    else {
        panic!("expected eval_derive_body to succeed for slot 0");
    };
    assert!(
        body.reflected_ingots.contains(&u_url),
        "expected eval_derive_body reflected_ingots to contain `u`, got {:?}",
        body.reflected_ingots
    );
    assert!(
        body.impl_ingots.contains(&u_url),
        "expected eval_derive_body impl_ingots to contain `u`, got {:?}",
        body.impl_ingots
    );

    // Part B: derive-body CTFE calling untrusted unsafe function in `u` is denied.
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
fn unbound_kind_vars_reserved_kind_binders_and_ordinary_param_spans() {
    let unbound_struct = r#"
struct Bad<X: (NoSuchKind)> {}
"#;
    assert_err_contains("unbound_kind_struct", unbound_struct, "kind");

    let unbound_arrow = r#"
trait Bad<X: * -> NoSuchKind> {}
"#;
    assert_err_contains("unbound_kind_arrow", unbound_arrow, "kind");

    let unbound_where = r#"
trait Bad<T> where T: (NoSuchKind) {}
"#;
    assert_err_contains("unbound_kind_where", unbound_where, "kind");

    let type_var_kind = r#"
trait Ok<kind K, P: K -> Constraint> {
    fn f(_ t: Type<(K)>)
}
"#;
    assert_err_contains("type_of_kind_param", type_var_kind, "kind");

    let reserved_kind_kw = r#"
trait Bad<kind kind, P: kind -> Constraint> {}
"#;
    assert_err_contains("reserved_kind_kw", reserved_kind_kw, "kind");

    let reserved_self = r#"
trait Bad<kind Self, P: Self -> Constraint> {}
"#;
    assert_err_contains("reserved_kind_self", reserved_self, "kind");

    // Span check: duplicate ordinary parameter after `kind K` must underline
    // `P: K -> Constraint` (col 19) and `P: * -> Constraint` (redefined), not `kind K` (col 11).
    let dup_after_kind = r#"
trait Bad<kind K, P: K -> Constraint, P: * -> Constraint> {}
"#;
    let (has_err, formatted) = check_single_file("dup_after_kind_span", dup_after_kind);
    assert!(has_err, "expected duplicate param diagnostic");
    assert!(
        formatted.contains("dup_after_kind_span.fe:2:19")
            && formatted.contains("^^^^^^^^^^^^^^^^^^  ------------------ `P` is redefined here"),
        "expected duplicate diagnostic anchored on both `P` params, got:\n{formatted}"
    );
    assert!(
        !formatted.contains("dup_after_kind_span.fe:2:11"),
        "span must not shift left onto `kind K` (col 11), got:\n{formatted}"
    );

    // Associated-type kind bounds must reject unbound or variable kind parameters.
    let assoc_unbound = r#"
trait BadAssoc {
    type Out: (NoSuchKind)
}
"#;
    assert_err_contains("assoc_unbound_kind", assoc_unbound, "kind");

    let assoc_var_kind = r#"
trait BadAssocVar<kind K, P: K -> Constraint> {
    type Out: (K)
}
"#;
    assert_err_contains("assoc_var_kind", assoc_var_kind, "kind");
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
        let _ = reflect::parameter(Mix, 1)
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
}
