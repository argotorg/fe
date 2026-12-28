//! Source-only kind binder and inference tests.

use common::{
    InputDb,
    diagnostics::{CompleteDiagnostic, Severity},
};
use fe_driver::DriverDataBase;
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
    let hir_diags = db.run_on_top_mod(top_mod);
    let has_errors = hir_diags.has_errors(&db);
    let formatted = hir_diags.format_diags(&db);
    let diagnostics = hir_diags.finalize(&db);
    (has_errors, formatted, diagnostics)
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
fn unknown_kind_stops_implicit_instantiation() {
    assert_err_contains(
        "unknown_arity",
        "fn bad<T: (Missing)>() -> T { quote { struct S {} } }",
        "kind `Missing` is not in scope",
    );
}

#[test]
fn multiline_binders() {
    assert_ok(
        "multiline_binders",
        "trait D<kind\nK, P: K -> Constraint, shape\nS> {}",
    );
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
static_assert(<V as D<trait WithDef<u8>>>::id() == 11)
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
    assert_err_contains("twin11_unused", unused_k, "kind binder `K` is unused");
    let duplicate_k = r#"
trait Bad<kind K, kind K, P: K -> Constraint> {}
"#;
    assert_err_contains(
        "twin11_dup",
        duplicate_k,
        "kind binder `K` is declared more than once",
    );
    assert_err_contains(
        "twin11_name_conflict",
        "trait Bad<kind K, K, P: (K)> {}",
        "kind binder `K` has the same name as a generic parameter",
    );

    let reserved_k = r#"
trait Bad<kind shape, P: shape -> Constraint> {}
"#;
    assert_err_contains("twin11_reserved", reserved_k, "`shape` is reserved");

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
fn kind_twin_12_ordinary_param_named_kind() {
    let src = r#"
struct Boxed<kind> {
    pub val: kind,
}

fn id<kind>(_ x: kind) -> kind {
    x
}

static_assert(id(Boxed { val: 5 }).val == 5)
"#;
    assert_ok("twin12_ordinary_kind_param", src);
}

#[test]
fn unbound_kind_vars_reserved_kind_binders_and_ordinary_param_spans() {
    assert_err_contains(
        "explicit_shape_bound",
        "trait Bad { type Out: (shape) }",
        "kind",
    );
    assert_err_contains(
        "explicit_shape_conflict",
        "trait Conflicting { type Out: * + (shape) }",
        "kind",
    );
    let unbound_struct = r#"
struct Bad<X: (NoSuchKind)> {}
"#;
    assert_err_contains(
        "unbound_kind_struct",
        unbound_struct,
        "kind `NoSuchKind` is not in scope",
    );

    let unbound_arrow = r#"
trait Bad<X: * -> NoSuchKind> {}
"#;
    assert_err_contains(
        "unbound_kind_arrow",
        unbound_arrow,
        "kind `NoSuchKind` is not in scope",
    );

    let unbound_where = r#"
trait Bad<T> where T: (NoSuchKind) {}
"#;
    assert_err_contains(
        "unbound_kind_where",
        unbound_where,
        "kind `NoSuchKind` is not in scope",
    );

    let type_var_kind = r#"
trait Ok<kind K, P: K -> Constraint> {
    fn f(_ t: Type<(K)>)
}
"#;
    assert_err_contains("type_of_kind_param", type_var_kind, "`K` is not found");

    let reserved_kind_kw = r#"
trait Bad<kind kind, P: kind -> Constraint> {}
"#;
    assert_err_contains("reserved_kind_kw", reserved_kind_kw, "kind");

    // Self is a reserved token. The parser rejects it before binder checking.
    let (errors, formatted, diagnostics) =
        file_diagnostics("reserved_self", "trait Bad<kind Self> {}");
    assert!(
        errors
            && diagnostics.iter().any(|d| {
                d.error_code.to_string() == "1-0001" && d.message.contains("generic parameter list")
            })
            && formatted.contains("reserved_self.fe:1:16"),
        "{formatted}"
    );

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
fn kind_only_generic_abi_event_and_error_structs_are_rejected() {
    let src = r#"
#[abi]
struct OrdinaryAbi<T> { pub value: u8 }
#[abi]
struct KindAbi<kind K> { pub value: u8 }

#[event]
struct OrdinaryEvent<T> {}
#[event]
struct KindEvent<kind K> {}

#[error]
struct OrdinaryError<T> {}
#[error]
struct KindError<kind K> {}
"#;
    let (_, formatted, diagnostics) = file_diagnostics("kind_only_generic_structs", src);
    for message in [
        "`#[abi]` structs must be non-generic",
        "`#[event]` structs must be non-generic",
        "`#[error]` structs must be non-generic",
    ] {
        assert_eq!(
            diagnostics.iter().filter(|d| d.message == message).count(),
            2,
            "expected matching diagnostics for ordinary and kind-only headers, got:\n{formatted}"
        );
    }
}

#[test]
fn a_kind_binder_preserves_the_location_of_a_required_trait_bound() {
    let src = r#"
trait Show {}
trait D<kind K, P: (K), T: Show> {
    fn call() -> bool
}
struct V {}
impl<T: Show> D<u8, T> for V {
    fn call() -> bool { true }
}
fn check() -> bool { <V as D<u8, bool>>::call() }
"#;
    let plain = src.replace("kind K, P: (K)", "P");
    for (name, source) in [("ordinary", plain.as_str()), ("kind", src)] {
        let (_, formatted, diagnostics) = file_diagnostics(name, source);
        let span = diagnostics
            .iter()
            .flat_map(|d| &d.sub_diagnostics)
            .find(|label| label.message == "required by this bound on `call`")
            .and_then(|label| label.span.as_ref())
            .unwrap_or_else(|| panic!("missing bound location:\n{formatted}"));
        let start = source.find("T: Show").unwrap() + "T: ".len();
        assert_eq!(
            std::ops::Range::<usize>::from(span.range),
            start..start + "Show".len(),
            "{formatted}"
        );
    }
}

#[test]
fn rigid_kind_application() {
    assert_err_contains(
        "rigid",
        "trait Apply<kind K, F: K -> *> { fn bad(_ x: F<u8>) }",
        "kind",
    );
}

#[test]
fn contradictory_trait_kind_arguments() {
    assert_err_contains(
        "contradiction",
        r#"
trait Both<kind K, A: (K), B: (K)> { fn check<T: (K)>() }
struct V {}
struct Boxed<T> { pub x: T }
impl Both<u8, Boxed> for V { fn check<T>() {} }
"#,
        "kind",
    );
}

#[test]
fn literal_receiver_infers_shared_kind() {
    assert_ok(
        "literal_kind",
        r#"
trait Show {}
trait Probe<kind K, P: K -> Constraint> { fn probe(self) -> usize }
impl Probe<trait Show> for String<2> {
    fn probe(self) -> usize { 2 }
}
fn check() -> usize { "ab".probe() }
"#,
    );
}

#[test]
fn written_trait_family_shares_inferred_kind_across_slots() {
    let declarations = r#"
trait Both<kind K, A: (K), B: (K)> {}
struct Fam<P: * -> Constraint> {}
struct Box<T> { value: T }
"#;
    assert_ok(
        "family_shared_kind",
        &format!("{declarations}\nfn good(_ x: Fam<trait Both<u8, u16>>) {{}}"),
    );
    assert_err_contains(
        "family_inferred_shape",
        &format!("{declarations}\nfn bad<shape S>(_ x: Fam<trait Both<S, (u8, u16)>>) {{}}"),
        "kind",
    );
    assert_err_contains(
        "family_conflicting_kind",
        &format!("{declarations}\nfn bad(_ x: Fam<trait Both<u8, Box>>) {{}}"),
        "kind",
    );
}

#[test]
fn bad_type_kind() {
    assert_err_contains(
        "bad_type_kind",
        "fn bad(_ t: Type<* -> Missing>) {}",
        "named kinds are unsupported",
    );
}

#[test]
fn closed_shape_kinds_in_type_values() {
    assert_ok(
        "shape_arrows",
        r#"
struct shape {}
struct Hold<T> {}
fn named(_ x: Hold<shape>) {}
fn domain(_ t: Type<shape -> *>) -> Type<(shape) -> *> { t }
fn codomain(_ t: Type<* -> shape>) {}
"#,
    );
}

#[test]
fn explicit_method_kind_inference() {
    assert_ok(
        "explicit_method_kind",
        r#"
struct S {}
struct Wrap<A> { x: A }
trait T<kind K, F: K -> *> {
    fn pick<X: (K)>(self, _ x: F<X>)
}
impl<kind L, G: L -> *> T<G> for S {
    fn pick<X: (L)>(self, _ x: G<X>) {}
}
fn run(_ s: S, _ x: Wrap<u8>) { s.pick<u8>(x) }
"#,
    );
    assert_err_contains(
        "rigid_method_kind",
        r#"
trait T<kind K, F: K -> *> {
    fn pick<X: (K)>(self, _ x: F<X>)
    fn bad<X: (K)>(self, _ x: F<X>) { self.pick<u8>(x) }
}
"#,
        "invalid type argument kind",
    );
}
