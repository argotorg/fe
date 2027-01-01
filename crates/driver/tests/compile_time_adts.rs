use common::{InputDb, compilation::Target, diagnostics::CompleteDiagnostic};
use fe_driver::DriverDataBase;
use hir::{
    analysis::diagnostics::DiagnosticVoucher, core::generation::ingot_generation_diagnostics,
};
use salsa::Setter;
use url::Url;

fn check_source(name: &str, source: &str) -> (DriverDataBase, Vec<CompleteDiagnostic>, String) {
    check_source_with_target(name, source, Target::Evm)
}

fn check_source_with_target(
    name: &str,
    source: &str,
    target: Target,
) -> (DriverDataBase, Vec<CompleteDiagnostic>, String) {
    let mut db = DriverDataBase::default();
    db.compilation_settings().set_target(&mut db).to(target);
    let url = Url::parse(&format!("file:///{name}.fe")).unwrap();
    let file = db.workspace().touch(&mut db, url, Some(source.to_string()));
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
    let hir_has_errors = hir_diags.has_errors(&db);
    let finalized_hir = hir_diags.finalize(&db);
    drop(hir_diags);
    diags.extend(finalized_hir);
    let sem_diags = if !hir_has_errors {
        db.mir_diagnostics_for_top_mod(top_mod)
    } else {
        Vec::new()
    };
    diags.extend(sem_diags);
    let combined = db.format_complete_diagnostics(&diags);
    (db, diags, combined)
}

#[test]
fn compile_time_struct_with_private_fields_copy_and_methods() {
    let source = r#"
use core::marker::Copy
use core::meta::{Code, Generate, Item, append, empty}

pub struct Surface {
    items: Code<Item>,
    enabled: bool,
}

impl Copy for Surface {}

impl Surface {
    pub fn empty() -> Self {
        Self { items: empty<Item>(), enabled: false }
    }

    pub fn from_items(_ items: Code<Item>, _ enabled: bool) -> Self {
        Self { items, enabled }
    }

    pub fn join(self, _ other: Self) -> Self {
        Self {
            items: append(self.items, other.items),
            enabled: self.enabled || other.enabled,
        }
    }

    pub fn finish(self) -> Code<Item> {
        if self.enabled {
            append(self.items, quote { pub const ENABLED: bool = true })
        } else {
            self.items
        }
    }
}

struct Gen {}
impl Generate for Gen {
    fn generate() -> Code<Item> uses (core::reflect::Reflect) {
        let a = Surface::from_items(quote { pub const A: u32 = 1 }, false)
        let b = Surface::from_items(quote { pub const B: u32 = 2 }, true)
        a.join(b).finish()
    }
}

pub mod out with (Gen)

static_assert(out::A == 1)
static_assert(out::B == 2)
static_assert(out::ENABLED)
"#;

    let (_, _, text) = check_source("ctfe_surface_struct", source);
    assert!(text.is_empty(), "unexpected diagnostics:\n{text}");
}

#[test]
fn compile_time_enum_tuple_and_record_variants() {
    let source = r#"
use core::meta::{Code, Generate, Item}
use core::num::IntDowncast
use core::reflect::{Field, Reflect, field}

pub struct Sample {
    pub x: u32,
}

pub enum Entry {
    Field(Field),
    Code { items: Code<Item>, flag: bool },
}

fn emit_entry(_ entry: Entry) -> Code<Item> uses (Reflect) {
    match entry {
        Entry::Field(f) => {
            let idx: u32 = core::reflect::field_index(f).downcast_truncate()
            quote { pub const FIELD_IDX: u32 = ${idx} }
        },
        Entry::Code { items, flag } => {
            if flag { items } else { core::meta::empty<Item>() }
        },
    }
}

struct Gen {}
impl Generate for Gen {
    fn generate() -> Code<Item> uses (Reflect) {
        let a = emit_entry(Entry::Field(field(Sample, 0)))
        let b = emit_entry(Entry::Code { items: quote { pub const FLAG: bool = true }, flag: true })
        core::meta::append(a, b)
    }
}

pub mod out with (Gen)

static_assert(out::FIELD_IDX == 0)
static_assert(out::FLAG)
"#;

    let (_, _, text) = check_source("ctfe_enum_variants", source);
    assert!(text.is_empty(), "unexpected diagnostics:\n{text}");
}

#[test]
fn generic_document_struct_is_colour_free() {
    let source = r#"
use core::marker::Copy
use core::meta::{Code, Generate, Item}

pub struct Document<S> {
    src: S,
    tag: u32,
}

impl<S: Copy> Copy for Document<S> {}

impl<S> Document<S> {
    pub fn new(_ src: own S, _ tag: u32) -> Self {
        Self { src, tag }
    }

    pub fn tag(self) -> u32 {
        self.tag
    }
}

struct Gen {}
impl Generate for Gen {
    fn generate() -> Code<Item> uses (core::reflect::Reflect) {
        let code_doc: Document<Code<Item>> = Document::new(quote { pub const X: u32 = 9 }, 7)
        let bytes_doc: Document<[u8; 2]> = Document::new([1, 2], 3)
        let sum = code_doc.tag() + bytes_doc.tag()
        quote { pub const SUM: u32 = ${sum} }
    }
}

pub mod out with (Gen)

static_assert(out::SUM == 10)
"#;

    let (_, _, text) = check_source("ctfe_generic_document", source);
    assert!(text.is_empty(), "unexpected diagnostics:\n{text}");
}

#[test]
fn compile_time_struct_and_enum_rejected_in_runtime_entries_and_callees() {
    let source = r#"
use core::meta::{Code, Item, empty}

struct MyMeta {
    code: Code<Item>,
}

enum MyMetaEnum {
    Item(Code<Item>),
}

fn helper(_ m: MyMeta) -> u32 {
    0
}

#[test]
fn in_test() {
    let _m = MyMeta { code: empty<Item>() }
    let _e = MyMetaEnum::Item(empty<Item>())
}

pub fn main() {
    let _ = helper(MyMeta { code: empty<Item>() })
}
"#;

    let (_, _, text) = check_source("ctfe_adt_runtime_reject", source);
    assert!(
        text.contains("error[3-0099]") && text.contains("MyMeta"),
        "expected error[3-0099] for MyMeta in runtime code, got:\n{text}"
    );
    assert!(
        text.contains("MyMetaEnum"),
        "expected error[3-0099] for MyMetaEnum in runtime code, got:\n{text}"
    );
}

#[test]
fn compile_time_struct_rejected_in_const_contract_abi_event_error_msg_type_derive_extern() {
    let source = r#"
use core::derive::Derive
use core::meta::{Code, Item, empty}

pub struct MyMeta {
    code: Code<Item>,
}

// 1. const item type
const LEAK_CONST: MyMeta = MyMeta { code: empty<Item>() }

// 2. contract field and init parameter
contract BadContract {
    m: MyMeta,
    init(_ p: MyMeta) {}
}

// 3. #[abi], #[event], #[error], and msg fields
#[abi]
struct BadAbi {
    pub m: MyMeta,
}

#[event]
struct BadEvent {
    pub m: MyMeta,
}

#[error]
struct BadError {
    pub m: MyMeta,
}

msg BadMsg {
    Ping { m: MyMeta },
}

// 4. Type value
fn as_type() -> Type {
    MyMeta
}

// 5. Derive target
trait Mark {}
struct Provider {}
impl Derive<trait Mark> for Provider {}
impl Mark for MyMeta with (Provider)

// 6. extern signature
extern {
    pub fn bad_extern(_ m: MyMeta)
}
"#;

    let (_, _, text) = check_source("ctfe_adt_boundaries_reject", source);
    assert!(
        text.contains("a compile-time-only type cannot be the type of a `const`"),
        "expected const boundary 3-0099, got:\n{text}"
    );
    assert!(
        text.contains("a compile-time-only type cannot be a contract `init` parameter"),
        "expected contract init boundary 3-0099, got:\n{text}"
    );
    let field_30099 = text
        .matches("a compile-time-only type cannot be a field")
        .count();
    assert!(
        field_30099 >= 5,
        "expected >= 5 field 3-0099 errors (contract + abi + event + error + msg), got {field_30099}:\n{text}"
    );
    assert!(
        text.contains("a compile-time-only type cannot be a `Type` value"),
        "expected Type value boundary 3-0099, got:\n{text}"
    );
    assert!(
        text.contains("compile-time-only type cannot be a `Type` value"),
        "expected Derive target boundary rejection, got:\n{text}"
    );
}

#[test]
fn compile_time_struct_rejected_in_native_extern_signature() {
    let source = r#"
use core::meta::{Code, Item}

pub struct MyMeta {
    code: Code<Item>,
}

pub struct PlainRuntime {
    x: u256,
}

extern {
    pub fn bad_extern(_ m: MyMeta) -> MyMeta
    pub fn bad_runtime_c_abi(_ r: PlainRuntime)
}
"#;
    let (_, _, text) = check_source_with_target("ctfe_adt_native_extern", source, Target::Native);
    let ct_errs = text
        .matches("a compile-time-only type cannot be an `extern` function")
        .count();
    assert_eq!(
        ct_errs, 2,
        "expected 2 extern 3-0099 errors (param + return) on Native, got {ct_errs}:\n{text}"
    );
    assert!(
        text.contains("error[3-0090]") && text.contains("PlainRuntime"),
        "expected ordinary runtime struct extern InvalidCAbi error[3-0090] on Native, got:\n{text}"
    );
    assert!(
        !text.contains("`MyMeta` cannot be passed")
            && !text.contains("`MyMeta` is not a valid C ABI"),
        "expected no redundant 3-0090 for MyMeta on Native, got:\n{text}"
    );
}

#[test]
fn nested_compile_time_adts_assoc_types_and_all_ct_carriers() {
    let source = r#"
use core::asset::Asset
use core::marker::Copy
use core::meta::{Code, Generate, Item, append, empty}
use core::reflect::{CompileTime, Field, Reflect, field}

pub struct Surface {
    items: Code<Item>,
    enabled: bool,
}

impl Copy for Surface {}

pub enum Entry {
    Field(Field),
    None,
}

pub struct Outer {
    pub surface: Surface,
    pub entry: Entry,
}

pub struct AllCarriers {
    pub ty: Type,
    pub ct: CompileTime,
    pub asset: Asset,
    pub fld: Field,
    pub code: Code<Item>,
}

pub trait Emitter {
    type Out
    fn emit() -> Self::Out
}

struct MyEmitter {}
impl Emitter for MyEmitter {
    type Out = Surface
    fn emit() -> Surface {
        Surface { items: quote { pub const OK: bool = true }, enabled: true }
    }
}

fn finish_outer(_ outer: Outer) -> Code<Item> {
    if outer.surface.enabled {
        outer.surface.items
    } else {
        empty<Item>()
    }
}

fn touch_carriers(_ c: AllCarriers) -> Code<Item> {
    c.code
}

pub struct Sample {
    pub x: u32,
}

struct Gen {}
impl Generate for Gen {
    fn generate() -> Code<Item> uses (Reflect) {
        let _ = touch_carriers
        let out = Outer {
            surface: MyEmitter::emit(),
            entry: Entry::Field(field(Sample, 0)),
        }
        append(finish_outer(out), empty<Item>())
    }
}

pub mod generated with (Gen)

static_assert(generated::OK)
"#;
    let (_, _, text) = check_source("ctfe_nested_and_carriers", source);
    assert!(text.is_empty(), "unexpected diagnostics:\n{text}");
}

#[test]
fn restored_2192_computed_fields_and_compile_time_struct_allow_decl_and_reject_boundaries() {
    let decl_only = r#"
use core::reflect::CompileTime

fn id_ty(_ t: Type) -> Type { t }
struct Boxed<T> { x: id_ty(T) }
type IdAlias<T> = id_ty(T)
struct BoxedAlias<T> { x: IdAlias<T> }
struct HoldsCompileTime { ct: CompileTime }
"#;
    let (_, _, decl_text) = check_source("ctfe_restored_2192_decl_ok", decl_only);
    assert!(
        decl_text.is_empty(),
        "expected declaration-only program to pass, got:\n{decl_text}"
    );

    let boundaries = r#"
use core::reflect::CompileTime

fn id_ty(_ t: Type) -> Type { t }
struct Boxed<T> { x: id_ty(T) }
type IdAlias<T> = id_ty(T)
struct BoxedAlias<T> { x: IdAlias<T> }
struct HoldsCompileTime { ct: CompileTime }

const BAD_BOXED: Boxed<Type> = Boxed { x: u256 }
const BAD_ALIAS: BoxedAlias<Type> = BoxedAlias { x: u256 }
const BAD_CT: HoldsCompileTime = HoldsCompileTime { ct: CompileTime {} }

contract BadHolder {
    a: Boxed<Type>,
    b: BoxedAlias<Type>,
    c: HoldsCompileTime,
}

fn boxed_ty() -> Type { Boxed<Type> }
fn alias_ty() -> Type { BoxedAlias<Type> }
fn ct_ty() -> Type { HoldsCompileTime }

fn use_boxed(_ a: Boxed<Type>) -> u256 { 0 }
fn use_alias(_ b: BoxedAlias<Type>) -> u256 { 0 }
fn use_ct(_ c: HoldsCompileTime) -> u256 { 0 }

pub fn main() {
    let _ = use_boxed
    let _ = use_alias
    let _ = use_ct
}
"#;
    let (_, _, text) = check_source("ctfe_restored_2192_boundaries", boundaries);
    for ty_name in ["Boxed<Type>", "BoxedAlias<Type>", "HoldsCompileTime"] {
        assert!(
            text.contains(&format!(
                "error[3-0099]: `{ty_name}` is a compile-time-only type"
            )),
            "expected 3-0099 for {ty_name}, got:\n{text}"
        );
    }
    assert!(
        text.matches("a compile-time-only type cannot be the type of a `const`")
            .count()
            >= 3,
        "expected 3 const boundary 3-0099 errors, got:\n{text}"
    );
    assert!(
        text.matches("a compile-time-only type cannot be a field")
            .count()
            >= 3,
        "expected 3 contract field 3-0099 errors, got:\n{text}"
    );
    assert!(
        text.matches("a compile-time-only type cannot be a `Type` value")
            .count()
            >= 3,
        "expected 3 Type value 3-0099 errors, got:\n{text}"
    );
}

#[test]
fn compile_time_adts_rejected_in_exports_recv_assoc_consts_msg_returns_and_all_extern_targets() {
    let sig_source = r#"
use core::meta::{Code, Item, empty}

pub struct MyMeta {
    code: Code<Item>,
}

impl std::abi::SolCompat for MyMeta {
    type S = u256
    const SOL_TYPE: u256 = 0
}

pub trait BadTrait {
    const BAD_ASSOC: MyMeta
}

struct ImplHolder {}
impl BadTrait for ImplHolder {
    const BAD_ASSOC: MyMeta = MyMeta { code: empty<Item>() }
}

msg BadMsg {
    #[selector = 1]
    FieldArg { m: MyMeta },
    #[selector = 2]
    RetDirect -> MyMeta,
    #[selector = 3]
    RetTuple -> (u256, MyMeta),
}

#[abi]
struct BadAbiNoCascade {
    pub m: MyMeta,
}

extern {
    pub fn ext_param(_ m: MyMeta)
    pub fn ext_ret() -> MyMeta
}
"#;
    let export_source = r#"
use core::meta::{Code, Item}

pub struct MyMeta {
    code: Code<Item>,
}

#[unsafe(export)]
pub fn exported_meta(_ m: MyMeta) -> i32 {
    0
}

#[unsafe(export)]
pub fn exported_diverge() -> MyMeta {
    loop {}
}
"#;
    let recv_source = r#"
use core::meta::{Code, Item, empty}

pub struct MyMeta {
    code: Code<Item>,
}

msg Ping {
    #[selector = 1]
    Go,
}

contract RecvHost {
    recv Ping {
        Go {} {
            let _m = MyMeta { code: empty<Item>() }
        }
    }
}
"#;
    for target in [Target::Evm, Target::Wasm, Target::Native] {
        let (_, _, text) = check_source_with_target("ctfe_adt_all_boundaries", sig_source, target);
        assert!(
            text.matches("a compile-time-only type cannot be the type of a `const`")
                .count()
                >= 2,
            "[{target:?}] expected trait + impl assoc const 3-0099 errors, got:\n{text}"
        );
        assert!(
            text.matches("a compile-time-only type cannot be a `msg` return type")
                .count()
                >= 2,
            "[{target:?}] expected msg return 3-0099 errors (direct + tuple), got:\n{text}"
        );
        assert!(
            text.contains("a compile-time-only type cannot be an `extern` function parameter")
                && text.contains(
                    "a compile-time-only type cannot be an `extern` function return type"
                ),
            "[{target:?}] expected extern param + return 3-0099 errors, got:\n{text}"
        );
        assert!(
            !text.contains("does not implement required ABI traits")
                && !text.contains("missing required ABI trait"),
            "[{target:?}] expected no cascading ABI/codec noise for compile-time-only fields, got:\n{text}"
        );

        let (_, _, export_text) =
            check_source_with_target("ctfe_adt_export_boundary", export_source, target);
        assert!(
            export_text
                .contains("a compile-time-only type cannot be an exported function parameter")
                && export_text.contains(
                    "a compile-time-only type cannot be an exported function return type"
                ),
            "[{target:?}] expected exported_meta/exported_diverge 3-0099, got:\n{export_text}"
        );
        assert!(
            !export_text.contains("error[3-0090]"),
            "[{target:?}] expected no redundant 3-0090 for exported_meta/exported_diverge, got:\n{export_text}"
        );

        if target == Target::Evm {
            let (_, _, recv_text) =
                check_source_with_target("ctfe_adt_recv_boundary", recv_source, target);
            assert!(
                recv_text.contains("a compile-time-only type cannot be a runtime value"),
                "[{target:?}] expected recv arm runtime value 3-0099, got:\n{recv_text}"
            );
        }
    }
}

#[test]
fn compile_time_adts_rejected_in_type_values_and_reflect() {
    let source = r#"
use core::meta::{Code, Item}
use core::reflect::{Reflect, field_count}

pub struct MyMeta {
    code: Code<Item>,
}

pub enum MyMetaEnum {
    One(Code<Item>),
}

pub struct Document<S> {
    src: S,
}

pub struct MetaWrap<T> {
    meta: Code<Item>,
    val: T,
}

fn direct_ty() -> Type { MyMeta }
fn enum_ty() -> Type { MyMetaEnum }
fn doc_ty() -> Type { Document<Code<Item>> }
fn hk_ty() -> Type { MetaWrap }

fn reflect_meta() -> usize uses (Reflect) {
    field_count(MyMeta)
}
"#;
    let (_, _, text) = check_source("ctfe_adt_type_and_reflect_reject", source);
    let type_val_errs = text
        .matches("a compile-time-only type cannot be a `Type` value")
        .count();
    assert_eq!(
        type_val_errs, 5,
        "expected 5 Type-value 3-0099 errors (MyMeta, MyMetaEnum, Document<Code<Item>>, MetaWrap, field_count), got {type_val_errs}:\n{text}"
    );
}

#[test]
fn compile_time_adts_rejected_as_derive_targets_individually() {
    let direct = r#"
use core::derive::Derive
use core::meta::{Code, Item}

pub struct MyMeta {
    code: Code<Item>,
}

trait Mark {}
struct Provider {}
impl Derive<trait Mark> for Provider {}
impl Mark for MyMeta with (Provider)
"#;
    let (_, _, direct_text) = check_source("ctfe_derive_direct_reject", direct);
    assert!(
        direct_text.contains("`MyMeta`: compile-time-only type cannot be a `Type` value"),
        "expected direct Derive target rejection for MyMeta, got:\n{direct_text}"
    );
    assert!(
        direct_text.contains("impl Mark for MyMeta with (Provider)"),
        "expected diagnostic located on direct derive target, got:\n{direct_text}"
    );

    let generic = r#"
use core::derive::Derive
use core::meta::{Code, Item}

pub struct MetaWrap<T> {
    meta: Code<Item>,
    val: T,
}

trait Mark {}
struct Provider {}
impl Derive<trait Mark> for Provider {}
impl<T> Mark for MetaWrap<T> with (Provider)
"#;
    let (_, _, generic_text) = check_source("ctfe_derive_generic_reject", generic);
    assert!(
        generic_text.contains("`MetaWrap<T>`: compile-time-only type cannot be a `Type` value"),
        "expected generic Derive target rejection for MetaWrap<T>, got:\n{generic_text}"
    );
    assert!(
        generic_text.contains("impl<T> Mark for MetaWrap<T> with (Provider)"),
        "expected diagnostic located on generic derive target, got:\n{generic_text}"
    );

    // Generated nested `impl ... with (...)` requests are separately unsupported by lowering.
    let generated = r#"
use core::derive::Derive
use core::meta::{Code, Generate, Item}
use core::reflect::Reflect

trait Mark {}
struct Provider {}
impl Derive<trait Mark> for Provider {}

struct ModGen {}
impl Generate for ModGen {
    fn generate() -> Code<Item> uses (Reflect) {
        quote {
            pub struct GenMeta {
                code: core::meta::Code<core::meta::Item>,
            }
            impl Mark for GenMeta with (Provider)
        }
    }
}

pub mod gen with (ModGen)
"#;
    let (_, _, gen_text) = check_source("ctfe_derive_generated_nested_unsupported", generated);
    assert!(
        gen_text.contains(
            "nested derive request `impl ... with (...)` inside generated output is not supported"
        ),
        "expected existing unsupported diagnostic for generated nested derive, got:\n{gen_text}"
    );
}

#[test]
fn diverging_runtime_entries_and_instantiated_callees_reject_compile_time_returns() {
    let main_src = r#"
use core::meta::{Code, Item}

pub struct MyMeta {
    code: Code<Item>,
}

pub fn main() -> MyMeta {
    loop {}
}
"#;
    let test_src = r#"
use core::meta::{Code, Item}

pub struct MyMeta {
    code: Code<Item>,
}

#[test]
fn bad_test() -> MyMeta {
    loop {}
}
"#;
    let callee_src = r#"
use core::meta::{Code, Item}

pub struct MyMeta {
    code: Code<Item>,
}

fn diverge<T>() -> T {
    loop {}
}

pub fn main() {
    let _ = diverge<MyMeta>()
}
"#;
    for target in [Target::Evm, Target::Wasm, Target::Native] {
        let (_, main_diags, main_text) =
            check_source_with_target("ctfe_diverge_main", main_src, target);
        let main_codes: Vec<_> = main_diags
            .iter()
            .map(|d| d.error_code.to_string())
            .collect();
        assert_eq!(
            main_codes,
            vec!["3-0099"],
            "[{target:?}] expected only 3-0099 on diverging main, got:\n{main_text}"
        );
        assert!(
            main_text.contains("a compile-time-only type cannot be a runtime function return type"),
            "[{target:?}] expected runtime return 3-0099 on diverging main, got:\n{main_text}"
        );

        let (_, test_diags, test_text) =
            check_source_with_target("ctfe_diverge_test", test_src, target);
        let test_codes: Vec<_> = test_diags
            .iter()
            .map(|d| d.error_code.to_string())
            .collect();
        assert_eq!(
            test_codes,
            vec!["3-0099"],
            "[{target:?}] expected only 3-0099 on diverging test, got:\n{test_text}"
        );

        let (_, _, callee_text) =
            check_source_with_target("ctfe_diverge_callee", callee_src, target);
        assert!(
            callee_text
                .contains("a compile-time-only type cannot be a runtime function return type"),
            "[{target:?}] expected runtime return 3-0099 on instantiated diverging callee, got:\n{callee_text}"
        );
    }
}

#[test]
fn msg_return_compile_time_types_report_3_0099_without_decode_cascade() {
    let cases = [
        (
            "msg_ret_direct",
            r#"
use core::meta::{Code, Item}
pub struct MyMeta { code: Code<Item> }
msg BadMsg {
    #[selector = 1]
    Go -> MyMeta,
}
"#,
        ),
        (
            "msg_ret_tuple",
            r#"
use core::meta::{Code, Item}
pub struct MyMeta { code: Code<Item> }
msg BadMsg {
    #[selector = 1]
    Go -> (u256, MyMeta),
}
"#,
        ),
        (
            "msg_ret_nested_wrapper",
            r#"
use core::meta::{Code, Item}
pub struct Wrap<T> { inner: T }
pub struct MyMeta { code: Code<Item> }
msg BadMsg {
    #[selector = 1]
    Go -> Wrap<MyMeta>,
}
"#,
        ),
    ];
    for (name, source) in cases {
        let (_, diags, text) = check_source(name, source);
        let codes: Vec<_> = diags.iter().map(|d| d.error_code.to_string()).collect();
        assert_eq!(
            codes,
            vec!["3-0099"],
            "[{name}] expected exactly [3-0099] without 6-0003/ABI cascades, got:\n{text}"
        );
        assert!(
            text.contains("a compile-time-only type cannot be a `msg` return type"),
            "[{name}] got:\n{text}"
        );
    }
}

#[test]
fn generated_wire_declarations_reject_compile_time_fields_and_move_only_ctfe_struct_works() {
    // Each generated wire declaration (#[abi], #[event], #[error], msg) rejects compile-time fields.
    let wire_cases = [
        (
            "gen_abi",
            r#"
            #[abi]
            pub struct GenAbi {
                pub m: MyMeta,
            }
"#,
        ),
        (
            "gen_event",
            r#"
            #[event]
            pub struct GenEvent {
                pub m: MyMeta,
            }
"#,
        ),
        (
            "gen_error",
            r#"
            #[error]
            pub struct GenError {
                pub m: MyMeta,
            }
"#,
        ),
        (
            "gen_msg",
            r#"
            pub msg GenMsg {
                #[selector = 1]
                Ping { m: MyMeta },
            }
"#,
        ),
    ];
    for (name, decl) in wire_cases {
        let gen_wire = format!(
            r#"
use core::meta::{{Code, Generate, Item}}
use core::reflect::Reflect

pub struct MyMeta {{
    code: Code<Item>,
}}

struct WireGen {{}}
impl Generate for WireGen {{
    fn generate() -> Code<Item> uses (Reflect) {{
        quote {{
{decl}
        }}
    }}
}}

pub mod gen_wire with (WireGen)
"#
        );
        let (_, _, wire_text) = check_source(name, &gen_wire);
        assert!(
            wire_text.contains("error[3-0099]")
                && wire_text.contains("a compile-time-only type cannot be a field"),
            "[{name}] expected field 3-0099 on generated wire declaration, got:\n{wire_text}"
        );
        assert!(
            !wire_text.contains("does not implement required ABI traits")
                && !wire_text.contains("missing required ABI trait"),
            "[{name}] expected no cascading ABI errors on generated wire fields, got:\n{wire_text}"
        );
    }

    // Diverging trait default method and bare `self` parameter on a compile-time receiver.
    let method_src = r#"
use core::meta::{Code, Item, empty}

pub struct MyMeta {
    code: Code<Item>,
}

trait BadDefault {
    fn diverge_self(self) -> MyMeta {
        loop {}
    }
}

impl BadDefault for MyMeta {}

pub fn main() {
    let m = MyMeta { code: empty<Item>() }
    let _ = m.diverge_self()
}
"#;
    let (_, _, method_text) = check_source("ctfe_diverging_trait_default_method", method_src);
    assert!(
        method_text.contains("a compile-time-only type cannot be a runtime function parameter")
            && method_text
                .contains("a compile-time-only type cannot be a runtime function return type"),
        "expected self-param and return 3-0099 on diverging trait default method, got:\n{method_text}"
    );

    // Move-only (non-Copy) compile-time struct consumed once via `own`.
    // (`carry` syntax lives on the M3 ownership stack, not on this base.)
    let move_only = r#"
use core::meta::{Code, Generate, Item, append}
use core::reflect::Reflect

pub struct Builder {
    items: Code<Item>,
}

impl Builder {
    pub fn start(_ items: own Code<Item>) -> Self {
        Self { items }
    }

    pub fn add(own self, _ extra: own Code<Item>) -> Self {
        Self { items: append(self.items, extra) }
    }

    pub fn finish(own self) -> Code<Item> {
        self.items
    }
}

struct Gen {}
impl Generate for Gen {
    fn generate() -> Code<Item> uses (Reflect) {
        let b = Builder::start(quote { pub const FIRST: u32 = 1 })
        b.add(quote { pub const SECOND: u32 = 2 }).finish()
    }
}

pub mod built with (Gen)

static_assert(built::FIRST == 1)
static_assert(built::SECOND == 2)
"#;
    let (_, _, move_text) = check_source("ctfe_move_only_builder", move_only);
    assert!(move_text.is_empty(), "unexpected diagnostics:\n{move_text}");
}

#[test]
fn instantiated_entry_and_export_signatures_reject_compile_time_adts() {
    let diag_codes = |diags: &[CompleteDiagnostic]| {
        diags
            .iter()
            .map(|d| d.error_code.to_string())
            .collect::<Vec<_>>()
    };

    // Case 1: generic #[test] callee instantiated with a compile-time-only ADT.
    for target in [Target::Evm, Target::Wasm, Target::Native] {
        let test_src = r#"
pub struct Meta {
    ty: Type,
}

#[test]
fn diverge<T>() -> T {
    loop {}
}

pub fn main() {
    let _ = diverge<Meta>()
}
"#;
        let (_, diags, text) = check_source_with_target(
            &format!("ctfe_generic_test_callee_{target:?}"),
            test_src,
            target,
        );
        assert!(
            text.contains("a compile-time-only type cannot be a runtime function return type")
                && text.contains("fn diverge<T>() -> T"),
            "[{target:?}] expected runtime return 3-0099 on generic #[test], got:\n{text}"
        );
        let codes = diag_codes(&diags);
        assert!(
            !codes.is_empty() && codes.iter().all(|c| c == "3-0099"),
            "[{target:?}] expected only 3-0099 diagnostics, got {codes:?}:\n{text}"
        );
    }

    let check_source_with_mir = |name: &str, source: &str, target: Target| {
        let mut db = DriverDataBase::default();
        db.compilation_settings().set_target(&mut db).to(target);
        let url = Url::parse(&format!("file:///{name}.fe")).unwrap();
        let file = db.workspace().touch(&mut db, url, Some(source.to_string()));
        let top_mod = db.top_mod(file);
        let hir_diags = db.run_on_top_mod(top_mod);
        let mut diags = hir_diags.finalize(&db);
        drop(hir_diags);
        diags.extend(db.mir_diagnostics_for_top_mod(top_mod));
        let text = db.format_complete_diagnostics(&diags);
        (diags, text)
    };

    // Case 2: generic `main` called from #[test] instantiated with a compile-time-only ADT.
    for target in [Target::Evm, Target::Wasm, Target::Native] {
        let main_src = r#"
pub struct Meta {
    ty: Type,
}

pub fn main<T>() -> T {
    loop {}
}

#[test]
fn caller() {
    let _ = main<Meta>()
}
"#;
        let (_, diags, text) = check_source_with_target(
            &format!("ctfe_generic_main_callee_{target:?}"),
            main_src,
            target,
        );
        let codes = diag_codes(&diags);
        if target == Target::Native {
            // Native rejects generic `main` returning `T` during HIR with `3-0091`
            // before MIR diagnostics run; running MIR directly also emits `3-0099`.
            assert!(
                codes.contains(&"3-0091".to_string()),
                "[Native] expected 3-0091 on generic main returning T, got {codes:?}:\n{text}"
            );
            let (mir_diags, mir_text) = check_source_with_mir(
                "ctfe_generic_main_callee_Native_mir",
                main_src,
                Target::Native,
            );
            assert!(
                diag_codes(&mir_diags).contains(&"3-0099".to_string())
                    && mir_text.contains(
                        "a compile-time-only type cannot be a runtime function return type"
                    ),
                "[Native] expected 3-0099 when MIR diagnostics run, got:\n{mir_text}"
            );
        } else {
            assert!(
                text.contains("a compile-time-only type cannot be a runtime function return type")
                    && text.contains("pub fn main<T>() -> T"),
                "[{target:?}] expected runtime return 3-0099 on generic main, got:\n{text}"
            );
            assert!(
                !codes.is_empty() && codes.iter().all(|c| c == "3-0099"),
                "[{target:?}] expected only 3-0099 diagnostics, got {codes:?}:\n{text}"
            );
        }
    }

    let count_raw_label = |diags: &[CompleteDiagnostic], needle: &str| {
        diags
            .iter()
            .filter(|d| {
                d.sub_diagnostics
                    .iter()
                    .any(|sub| sub.message.contains(needle))
            })
            .count()
    };

    // Case 3: mixed concrete + generic #[test] signature (run MIR even after
    // HIR rejects concrete `_ a: Meta` to prove zero cross-pass duplicate on
    // the raw diagnostic vector and exact rejection on the instantiated return).
    let mixed_test = r#"
pub struct Meta {
    ty: Type,
}

#[test]
fn mixed<T>(_ a: Meta) -> T {
    loop {}
}

#[test]
fn caller() {
    let _ = mixed<Meta>(Meta { ty: u32 })
}
"#;
    let (mixed_test_diags, mixed_test_text) =
        check_source_with_mir("ctfe_mixed_generic_test", mixed_test, Target::Evm);
    assert_eq!(
        count_raw_label(
            &mixed_test_diags,
            "a compile-time-only type cannot be a runtime function parameter",
        ),
        1,
        "expected exactly 1 raw runtime parameter diagnostic (no cross-pass duplicate), got:\n{mixed_test_text}"
    );
    assert_eq!(
        count_raw_label(
            &mixed_test_diags,
            "a compile-time-only type cannot be a runtime function return type",
        ),
        1,
        "expected exactly 1 raw runtime return diagnostic, got:\n{mixed_test_text}"
    );

    // Case 4: mixed concrete + generic #[unsafe(export)] on Wasm (run MIR even
    // after HIR rejects concrete `_ a: Meta` to prove zero cross-pass duplicate
    // on the raw diagnostic vector and exported-position wording on return).
    let mixed_export = r#"
pub struct Meta {
    ty: Type,
}

#[unsafe(export)]
pub fn mixed_export<T>(_ a: Meta) -> T {
    loop {}
}

pub fn main() {
    let _ = mixed_export<Meta>(Meta { ty: u32 })
}
"#;
    let (mixed_export_diags, mixed_export_text) =
        check_source_with_mir("ctfe_mixed_generic_export", mixed_export, Target::Wasm);
    assert_eq!(
        count_raw_label(
            &mixed_export_diags,
            "a compile-time-only type cannot be an exported function parameter",
        ),
        1,
        "expected exactly 1 raw exported parameter diagnostic (no cross-pass duplicate), got:\n{mixed_export_text}"
    );
    assert_eq!(
        count_raw_label(
            &mixed_export_diags,
            "a compile-time-only type cannot be an exported function return type",
        ),
        1,
        "expected exactly 1 raw exported return diagnostic, got:\n{mixed_export_text}"
    );
}
