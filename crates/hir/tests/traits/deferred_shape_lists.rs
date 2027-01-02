use camino::Utf8PathBuf;
use common::diagnostics::{CompleteDiagnostic, cmp_complete_diagnostics};
use fe_hir::{
    hir_def::TopLevelMod,
    test_db::{HirAnalysisTestDb, initialize_test_analysis_pass},
};

fn diagnostics_for<'db>(
    db: &'db HirAnalysisTestDb,
    top_mod: TopLevelMod<'db>,
) -> Vec<CompleteDiagnostic> {
    let mut manager = initialize_test_analysis_pass();
    let mut diags: Vec<_> = manager
        .run_on_module(db, top_mod)
        .into_iter()
        .map(|diag| diag.to_complete(db))
        .collect();
    diags.sort_by(cmp_complete_diagnostics);
    diags
}

fn check_valid(name: &str, src: &str) {
    let mut db = HirAnalysisTestDb::default();
    let file = db.new_stand_alone(Utf8PathBuf::from(name), src);
    let (top_mod, _) = db.top_mod(file);
    db.assert_no_diags(top_mod);
}

fn check_diags(name: &str, src: &str) -> Vec<CompleteDiagnostic> {
    let mut db = HirAnalysisTestDb::default();
    let file = db.new_stand_alone(Utf8PathBuf::from(name), src);
    let (top_mod, _) = db.top_mod(file);
    diagnostics_for(&db, top_mod)
}

#[test]
fn deferred_shape_list_in_impl_header() {
    check_valid(
        "deferred_shape_list_in_impl_header.fe",
        r#"
trait Tag {
    const V: usize
}
impl Tag for u8 {
    const V: usize = 1
}
struct Wrap<shape A> {}
impl Tag for Wrap<(own [u8; { <u8 as Tag>::V + 1 }], u8)> {
    const V: usize = 2
}
"#,
    );
}

#[test]
fn deferred_shape_list_in_impl_where_clause() {
    check_valid(
        "deferred_shape_list_in_impl_where_clause.fe",
        r#"
trait Tag {
    const V: usize
}
impl Tag for u8 {
    const V: usize = 1
}
trait NeedShape<shape A> {}
impl<shape A> NeedShape<A> for u8 {}
impl Tag for u16 where u8: NeedShape<(own [u8; { <u8 as Tag>::V + 1 }], u8)> {
    const V: usize = 2
}
"#,
    );
}

#[test]
fn deferred_shape_arg_in_generic_defaults() {
    check_valid(
        "deferred_shape_arg_struct_default.fe",
        r#"
struct Wrap<shape A> {}
const fn f() -> usize {
    let _x: S = S {}
    2
}
struct S<T = Wrap<(own [u8; { f() }], u8)>> {}
"#,
    );
    check_valid(
        "deferred_shape_arg_boxed_struct_default.fe",
        r#"
struct Wrap<shape A> {}
struct Box<T> {}
const fn f() -> usize {
    let _x: Box<S> = Box {}
    2
}
struct S<T = Wrap<(own [u8; { f() }], u8)>> {}
"#,
    );
    check_valid(
        "deferred_shape_arg_ord_trait_default.fe",
        r#"
trait TakeShape<shape A> {
    type Out
}
impl<shape A> TakeShape<A> for u8 {
    type Out = u8
}
const fn f() -> usize {
    let _x: S = S {}
    2
}
struct S<T = <u8 as TakeShape<(own [u8; { f() }], u8)>>::Out> {}
"#,
    );
    check_valid(
        "deferred_shape_arg_unmoded_elem_default.fe",
        r#"
struct Wrap<shape A> {}
const fn f() -> usize {
    let _x: S = S {}
    2
}
struct S<T = Wrap<(own u8, [u8; { f() }])>> {}
"#,
    );
    check_valid(
        "deferred_shape_arg_fn_ref_default.fe",
        r#"
struct Wrap<shape A> {}
fn take(_ x: S) {}
const fn f() -> usize {
    let _ = take
    2
}
struct S<T = Wrap<(own [u8; { f() }], u8)>> {}
"#,
    );
    check_valid(
        "deferred_shape_param_tuple_impl.fe",
        r#"
trait Tag {
    const V: usize
}
impl Tag for u8 {
    const V: usize = 1
}
struct Wrap<shape A> {}
impl<shape A> Tag for Wrap<(A, [u8; { <u8 as Tag>::V + 1 }])> {
    const V: usize = 2
}
"#,
    );
    check_valid(
        "deferred_shape_param_tuple_default.fe",
        r#"
struct Wrap<shape A> {}
const fn f() -> usize {
    let _x: S<(own u8,)> = S {}
    2
}
struct S<shape A, T = Wrap<(A, [u8; { f() }])>> {}
"#,
    );
    check_valid(
        "deferred_assoc_shape_tuple_impl.fe",
        r#"
trait HasShape {
    shape Step
}
trait Tag {
    const V: usize
}
impl Tag for u8 {
    const V: usize = 1
}
struct Wrap<shape A> {}
impl<T: HasShape> Tag for Wrap<(T::Step<ref>, [u8; { <u8 as Tag>::V + 1 }])> {
    const V: usize = 2
}
"#,
    );
    check_valid(
        "deferred_nested_product_impl.fe",
        r#"
trait Tag {
    const V: usize
}
impl Tag for u8 {
    const V: usize = 1
}
struct Wrap<shape A> {}
impl Tag for Wrap<((own [u8; { <u8 as Tag>::V + 1 }], u8), ref u16)> {
    const V: usize = 2
}
"#,
    );
    check_valid(
        "deferred_nested_product_default.fe",
        r#"
struct Wrap<shape A> {}
const fn f() -> usize {
    let _x: S = S {}
    2
}
struct S<T = Wrap<((own [u8; { f() }], u8), ref u16)>> {}
"#,
    );
    let diags = check_diags(
        "deferred_non_star_mode_payload_default.fe",
        r#"
struct Wrap<shape A> {}
struct Box<T> {}
const fn f() -> usize {
    let _x: Good = Good {}
    2
}
struct Good<T = Wrap<(own [u8; { f() }], u8)>> {}
struct Bad<T = Wrap<(own Box, [u8; { f() }])>> {}
"#,
    );
    assert!(
        !diags.is_empty(),
        "expected diagnostic for non-star mode payload in default, got none"
    );
    let diags = check_diags(
        "deferred_shape_grants_mut_default.fe",
        r#"
trait HasShape {
    shape Step
}
struct Arr<const N: usize> {}
const fn f() -> usize {
    let _x: Good = Good {}
    2
}
struct Good<A = Arr<{ f() }>> {}
struct Bad<T = HasShape<Step<ref> = mut [u8; { f() }]>> {}
"#,
    );
    assert!(
        !diags.is_empty(),
        "expected diagnostic for shape grants mut in default, got none"
    );
}

#[test]
fn deferred_visit_path_args_does_not_evaluate_const_bodies() {
    let cases = [
        (
            "g01b.fe",
            r#"
struct Arr<const N: usize> {}
trait Rel<X> {}
const fn f() -> usize {
    let _x: Good = Good {}
    2
}
struct Good<A = Arr<{ f() }>> {}
struct Bad<T = Rel<Arr<{ f() }>>> {}
"#,
        ),
        (
            "g03c.fe",
            r#"
trait HasShape { shape Step }
struct Arr<const N: usize> {}
const fn f() -> usize {
    let _x: Good = Good {}
    2
}
struct Good<A = Arr<{ f() }>> {}
struct Bad<T = HasShape<Step<ref> = [u8; { f() }]>> {}
"#,
        ),
        (
            "g03d.fe",
            r#"
trait HasShape { shape Step }
struct Arr<const N: usize> {}
const fn f() -> usize {
    let _x: Good = Good {}
    2
}
struct Good<A = Arr<{ f() }>> {}
struct Bad<T = HasShape<Step<ref> = own [u8; { f() }]>> {}
"#,
        ),
        (
            "g04b.fe",
            r#"
trait Rel { type Item }
struct Arr<const N: usize> {}
const fn f() -> usize {
    let _x: Good = Good {}
    2
}
struct Good<A = Arr<{ f() }>> {}
struct Bad<T = Rel<Item = [u8; { f() }]>> {}
"#,
        ),
        (
            "g05a.fe",
            r#"
trait Rel<X> {}
struct Arr<const N: usize> {}
const fn f() -> usize {
    let _x: Good = Good {}
    2
}
struct Good<A = Arr<{ f() }>> {}
struct Bad<T = Rel<[u8; { f() }]>> {}
"#,
        ),
        (
            "g05b.fe",
            r#"
trait Rel<X> { type Item }
struct Arr<const N: usize> {}
const fn f() -> usize {
    let _x: Good = Good {}
    2
}
struct Good<A = Arr<{ f() }>> {}
struct Bad<T = Rel<[u8; { f() }], Item = u8>> {}
"#,
        ),
    ];
    for (name, src) in cases {
        let diags = check_diags(name, src);
        assert!(
            diags.iter().any(|d| d.message == "expected type item here"),
            "expected `expected type item here` for {name}, got: {diags:#?}"
        );
    }
}

#[test]
fn deferred_visit_trait_ref_does_not_evaluate_const_bodies() {
    let cases = [
        (
            "g01c.fe",
            r#"
struct Arr<const N: usize> {}
trait Rel<X, Y> { type Out }
const fn f() -> usize {
    let _x: Good = Good {}
    2
}
struct Good<A = Arr<{ f() }>> {}
struct Bad<T = <u8 as Rel<Arr<{ f() }>, _>>::Out> {}
"#,
        ),
        (
            "g04c.fe",
            r#"
trait Rel<X> { type Item }
struct Arr<const N: usize> {}
const fn f() -> usize {
    let _x: Good = Good {}
    2
}
struct Good<A = Arr<{ f() }>> {}
struct Bad<T = <u8 as Rel<_, Item = [u8; { f() }]>>::Item> {}
"#,
        ),
        (
            "g05c.fe",
            r#"
trait HasShape<X> { shape Step }
struct Arr<const N: usize> {}
const fn f() -> usize {
    let _x: Good = Good {}
    2
}
struct Good<A = Arr<{ f() }>> {}
struct Bad<T = <u8 as HasShape<_, Step<ref> = [u8; { f() }]>>::Step<ref>> {}
"#,
        ),
    ];
    for (name, src) in cases {
        let diags = check_diags(name, src);
        assert!(
            !diags.is_empty(),
            "expected diagnostics for {name}, got none"
        );
    }
}

#[test]
fn normalization_and_impl_self_projection_semantics_preserved() {
    let diags = check_diags(
        "growing_proj_in_default.fe",
        r#"
trait Tr { type Out }
struct W<T> { t: T }
impl<T> Tr for W<T> { type Out = <W<(T, T)> as Tr>::Out }
struct S<T = <W<u8> as Tr>::Out> {}
"#,
    );
    assert!(
        diags
            .iter()
            .any(|d| d.message == "type normalization limit exceeded"),
        "expected `type normalization limit exceeded`, got: {diags:#?}"
    );

    let diags = check_diags(
        "growing_proj_anon_const_in_default.fe",
        r#"
trait Tr<const N: usize> { type Out }
struct W<T> { t: T }
impl<T> Tr<2> for W<T> { type Out = <W<(T, T)> as Tr<{ 1 + 1 }>>::Out }
struct S<T = <W<u8> as Tr<{ 1 + 1 }>>::Out> {}
"#,
    );
    assert!(
        diags
            .iter()
            .any(|d| d.message == "type normalization limit exceeded"),
        "expected `type normalization limit exceeded`, got: {diags:#?}"
    );

    check_valid(
        "impl_self_anon_const_method_lookup.fe",
        r#"
trait Tr<const N: usize> { type Out }
impl Tr<2> for u8 { type Out = u16 }
trait Foo { fn go(self) -> u16 }
impl Foo for <u8 as Tr<{ 1 + 1 }>>::Out {
    fn go(self) -> u16 { self }
}
fn use_foo(x: u16) -> u16 { x.go() }
"#,
    );

    check_valid(
        "impl_self_where_assoc_anon_const_method_lookup.fe",
        r#"
trait Tr<const N: usize> { type Out }
impl Tr<2> for u8 { type Out = u16 }
trait Foo { fn go(self) -> u16 }
impl<T> Foo for <T as Tr<{ 1 + 1 }>>::Out where T: Tr<2, Out = u16> {
    fn go(self) -> u16 { self }
}
fn use_foo(x: u16) -> u16 { x.go() }
"#,
    );
}
