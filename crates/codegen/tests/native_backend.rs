#![cfg(all(
    feature = "cranelift",
    any(target_arch = "x86_64", target_arch = "aarch64")
))]

use common::{InputDb, compilation::Target};
use driver::DriverDataBase;
use fe_codegen::{
    NativeOutputKind, NativeOutputSelection, NativeTarget, OptLevel, emit_module_native_artifacts,
};
use mir::{build_native_package, runtime::format_runtime_package};
use salsa::Setter;
use url::Url;

fn with_top_mod_for_source<T>(
    name: &str,
    source: &str,
    f: impl for<'db> FnOnce(&'db DriverDataBase, hir::hir_def::TopLevelMod<'db>) -> T,
) -> T {
    let mut db = DriverDataBase::default();
    db.compilation_settings()
        .set_target(&mut db)
        .to(Target::Native);
    let url = Url::parse(&format!("file:///{name}")).expect("test URL should parse");
    let file = db.workspace().touch(&mut db, url, Some(source.to_string()));
    let top_mod = db.top_mod(file);
    f(&db, top_mod)
}

#[test]
fn native_executable_roots_main_and_reachable_generic_helpers_only() {
    let ir = with_top_mod_for_source(
        "native_main_root.fe",
        r#"
pub fn unused<const N: usize>() -> usize {
    N
}

fn identity<T>(value: own T) -> T {
    value
}

pub fn main() -> i32 {
    identity(value: 42)
}
"#,
        |db, top_mod| fe_codegen::emit_module_native_ir(db, top_mod, fe_codegen::OptLevel::O0),
    )
    .expect("native executable should ignore unreachable generic roots");

    assert!(ir.contains("%main"), "missing main function:\n{ir}");
    assert!(ir.contains("identity"), "missing reachable helper:\n{ir}");
    assert!(
        !ir.contains("unused"),
        "found unreachable generic root:\n{ir}"
    );
}

#[test]
fn native_modules_keep_only_the_runtime_functions_they_call() {
    // The first `main` cannot panic, so nothing of `core::rt` remains. The
    // second can overflow: it keeps the panic report and its C imports, but
    // neither the allocator's release nor the `fe test` hook.
    for (name, source, kept, dropped) in [
        (
            "native_runtime_unused.fe",
            "pub fn main() -> i32 {\n    0\n}\n",
            &[][..],
            &[
                "declare external",
                "%report_",
                "__fe_native_symtab",
                "__fe_native_frame_pointer",
                "__fe_panic_",
            ][..],
        ),
        (
            "native_runtime_panics.fe",
            "use std::env::Args\npub fn main() -> i32 uses (args: Args) {\n    let argc: i32 = args.count().downcast_truncate()\n    argc + 1\n}\n",
            &["%report_panic(", "declare external %write("][..],
            &["%malloc(", "%dealloc(", "%free(", "__fe_revert"][..],
        ),
    ] {
        let ir = with_top_mod_for_source(name, source, |db, top_mod| {
            fe_codegen::emit_module_native_ir(db, top_mod, fe_codegen::OptLevel::O0)
        })
        .expect("native executable should lower");
        for function in kept {
            assert!(ir.contains(function), "{name}: missing {function}:\n{ir}");
        }
        for function in dropped {
            assert!(!ir.contains(function), "{name}: kept {function}:\n{ir}");
        }
    }
}

#[test]
fn native_entry_symbol_is_reserved_when_reachable_helpers_are_named_main() {
    let ir = with_top_mod_for_source(
        "native_entry_collision.fe",
        include_str!("../../fe/tests/fixtures/cli_output/native/entry_name_collision.fe"),
        |db, top_mod| fe_codegen::emit_module_native_ir(db, top_mod, fe_codegen::OptLevel::O0),
    )
    .expect("native entry should retain its symbol when reachable helpers are named main");

    assert!(
        ir.contains("func public %main(v0.i32, v1.**i8) -> i32"),
        "missing exported C main:\n{ir}"
    );
    assert!(
        ir.contains("func private %__fe_native_main() -> i32"),
        "missing Fe entry:\n{ir}"
    );
    assert_eq!(
        ir.lines()
            .filter(|line| line.starts_with("func ") && line.contains("__main("))
            .count(),
        3,
        "associated, trait, and module helpers should have qualified symbols:\n{ir}"
    );
    assert_eq!(
        ir.lines()
            .filter(|line| line.contains(" = call %") && line.contains("__main"))
            .count(),
        3,
        "missing calls:\n{ir}"
    );
}

#[test]
fn native_executable_rejects_main_outside_the_root_scope() {
    let error = with_top_mod_for_source(
        "nested_main_only.fe",
        "mod nested { pub fn main() -> i32 { 0 } }\n",
        |db, top_mod| fe_codegen::emit_module_native_ir(db, top_mod, fe_codegen::OptLevel::O0),
    )
    .expect_err("a nested main is not the executable entry");

    assert!(
        error
            .to_string()
            .contains("requires `pub fn main()` or `pub fn main() -> i32`"),
        "unexpected error: {error}"
    );
}

#[test]
fn native_ir_uses_host_isa_and_target_neutral_signed_division() {
    let ir = with_top_mod_for_source(
        "native_div.fe",
        r#"
pub fn divide(left: i32, right: i32) -> i32 {
    left / right
}

pub fn main() -> i32 {
    divide(84, 2)
}
"#,
        |db, top_mod| fe_codegen::emit_module_native_ir(db, top_mod, fe_codegen::OptLevel::O0),
    )
    .expect("native IR emission should succeed");

    let expected_target = if cfg!(target_arch = "x86_64") {
        "x86_64-unknown-native"
    } else {
        "aarch64-unknown-native"
    };
    assert!(ir.contains(expected_target), "unexpected native IR:\n{ir}");
    assert!(ir.contains("sdiv"), "expected target-neutral sdiv:\n{ir}");
    assert!(
        !ir.contains("evm_sdiv"),
        "found EVM division in native IR:\n{ir}"
    );
}

#[test]
fn native_object_emission_requires_c_main_signature() {
    let error = with_top_mod_for_source(
        "invalid_main.fe",
        "pub fn main() -> u64 { 0 }\n",
        |db, top_mod| fe_codegen::emit_module_native_object(db, top_mod, fe_codegen::OptLevel::O0),
    )
    .expect_err("native object emission should reject a non-C main signature");

    assert!(
        error
            .to_string()
            .contains("native executable `main` must have signature `pub fn main()` or"),
        "unexpected error: {error}"
    );
}

#[test]
fn native_object_emission_produces_host_object() {
    let object = with_top_mod_for_source(
        "native_object.fe",
        "pub fn main() -> i32 { 0 }\n",
        |db, top_mod| fe_codegen::emit_module_native_object(db, top_mod, fe_codegen::OptLevel::O1),
    )
    .expect("native object emission should succeed");

    assert!(!object.is_empty(), "native object must not be empty");
}

#[test]
fn native_import_symbols_are_reserved_from_local_helpers() {
    let ir = with_top_mod_for_source(
        "native_import_collision.fe",
        r#"
extern {
    fn putchar(_ c: i32) -> i32
}
mod local { pub fn putchar(value: i32) -> i32 { value + 1 } }
pub fn main() -> i32 {
    let _ = unsafe { putchar(65) }
    local::putchar(value: 41)
}
"#,
        |db, top_mod| fe_codegen::emit_module_native_ir(db, top_mod, fe_codegen::OptLevel::O0),
    )
    .expect("native imports should retain their host symbol");
    assert!(
        ir.contains("declare external %putchar(i32) -> i32"),
        "missing host import:\n{ir}"
    );
    assert!(
        ir.contains("local__putchar"),
        "missing qualified local helper:\n{ir}"
    );
}

#[test]
fn native_variadic_calls_share_one_declaration() {
    let ir = with_top_mod_for_source(
        "native_variadic.fe",
        r#"
extern {
    fn printf(_ format: *u8, ...) -> i32
}
pub fn main() -> i32 {
    let format = core::ptr::alloc_bytes(1)
    let _ = unsafe { printf(format) }
    let _ = unsafe { printf(format, 7 as i32, 8 as i64, format) }
    0
}
"#,
        |db, top_mod| fe_codegen::emit_module_native_ir(db, top_mod, fe_codegen::OptLevel::O0),
    )
    .expect("a variadic import should lower");
    assert_eq!(
        ir.matches("declare external %printf(*i8, ...) -> i32;")
            .count(),
        1,
        "every call should share one variadic import:\n{ir}"
    );
    let calls: Vec<_> = ir
        .lines()
        .filter(|line| line.contains("call %printf"))
        .collect();
    assert_eq!(calls.len(), 2, "{ir}");
    assert!(calls[1].contains("7.i32 8.i64"), "{ir}");
}

#[test]
fn native_effect_place_is_one_object_across_calls() {
    let ir = with_top_mod_for_source(
        "native_effect_place.fe",
        r#"
struct Handle { value: i32, calls: i32 }
fn step() uses (handle: mut Handle) { handle.calls += 1 }
pub fn main() -> i32 {
    var handle = Handle { value: 20, calls: 0 }
    with (handle) {
        step()
        step()
    }
    handle.calls
}
"#,
        |db, top_mod| fe_codegen::emit_module_native_ir(db, top_mod, fe_codegen::OptLevel::O0),
    )
    .expect("native effect place IR");
    let roots = ir
        .lines()
        .filter(|line| line.contains(" = obj.alloc "))
        .map(|line| line.trim().split_once('.').expect("object local").0)
        .collect::<Vec<_>>();
    let arguments = ir
        .lines()
        .filter(|line| line.contains("call %step "))
        .map(|line| {
            line.rsplit_once(' ')
                .expect("effect argument")
                .1
                .trim_end_matches(';')
        })
        .collect::<Vec<_>>();
    assert_eq!(arguments.len(), 2, "two provider calls:\n{ir}");
    assert_eq!(arguments[0], arguments[1], "one provider identity:\n{ir}");
    assert!(
        roots.contains(&arguments[0]),
        "provider uses object storage:\n{ir}"
    );
}

#[test]
fn native_trait_effect_calls_share_the_captured_object_before_optimization() {
    let ir = with_top_mod_for_source(
        "native_provider_identity.fe",
        r#"
trait Tick { fn next(mut self) -> i32 }
struct Counter { value: i32 }
impl Tick for Counter {
    fn next(mut self) -> i32 {
        self.value += 1
        self.value
    }
}
fn counter() -> Counter { Counter { value: 0 } }
fn step_effect() -> i32 uses (tick: mut Tick) { tick.next() }
pub fn main() -> i32 {
    with (Tick = counter()) { step_effect() + step_effect() }
}
"#,
        |db, top_mod| fe_codegen::emit_module_native_ir(db, top_mod, fe_codegen::OptLevel::O0),
    )
    .expect("native provider IR");
    let main = ir
        .split_once("func private %__fe_native_main()")
        .expect("main function")
        .1
        .split_once("\n}")
        .expect("main body")
        .0;
    let roots = main
        .lines()
        .filter(|line| line.contains(" = obj.alloc "))
        .map(|line| line.trim().split_once('.').expect("object local").0)
        .collect::<Vec<_>>();
    assert_eq!(roots.len(), 1, "one captured provider object:\n{main}");
    let arguments = main
        .lines()
        .filter(|line| line.contains(" = call %") && line.contains("step_effect"))
        .map(|line| {
            line.rsplit_once(' ')
                .expect("effect argument")
                .1
                .trim_end_matches(';')
        })
        .collect::<Vec<_>>();
    assert_eq!(arguments, vec![roots[0], roots[0]], "{main}");
}

#[test]
fn native_entry_keeps_its_arguments_for_std_env() {
    let ir = with_top_mod_for_source(
        "native_args.fe",
        "use std::env::Args\npub fn main() -> i32 uses (args: Args) {\n    args.get(args.count() - 1).len().downcast_unchecked()\n}\n",
        |db, top_mod| fe_codegen::emit_module_native_ir(db, top_mod, fe_codegen::OptLevel::O0),
    )
    .unwrap();
    assert!(
        ir.contains("func public %main(v0.i32, v1.**i8) -> i32"),
        "{ir}"
    );
    assert!(ir.contains("global private i32 $__fe_argc;"), "{ir}");
    assert!(ir.contains("mstore $__fe_argc v0 i32;"), "{ir}");
    assert!(ir.contains("$__fe_argv"), "{ir}");

    // A program that reads no arguments keeps none.
    let ir = with_top_mod_for_source(
        "native_no_args.fe",
        "pub fn main() -> i32 { 0 }",
        |db, top_mod| fe_codegen::emit_module_native_ir(db, top_mod, fe_codegen::OptLevel::O0),
    )
    .unwrap();
    assert!(
        ir.contains("func public %main(v0.i32, v1.**i8) -> i32"),
        "{ir}"
    );
    assert!(!ir.contains("__fe_argc"), "{ir}");
}

#[test]
fn native_environ_reads_the_c_library_global() {
    let ir = with_top_mod_for_source(
        "native_environ.fe",
        "extern {\n    fn __fe_native_environ() -> **u8\n}\npub fn main() -> i32 {\n    if unsafe { __fe_native_environ() } as usize == 0 { 1 } else { 0 }\n}\n",
        |db, top_mod| fe_codegen::emit_module_native_ir(db, top_mod, fe_codegen::OptLevel::O0),
    )
    .unwrap();
    assert!(ir.contains("global external *i8 $environ;"), "{ir}");
    assert!(ir.contains("mload $environ *i8;"), "{ir}");

    let argv_ir = with_top_mod_for_source(
        "native_argv.fe",
        "extern {\n    fn __fe_native_argv() -> **u8\n}\npub fn main() -> i32 {\n    if unsafe { __fe_native_argv() } as usize == 0 { 1 } else { 0 }\n}\n",
        |db, top_mod| fe_codegen::emit_module_native_ir(db, top_mod, fe_codegen::OptLevel::O0),
    )
    .unwrap();
    assert!(
        argv_ir.contains("global private *i8 $__fe_argv;"),
        "{argv_ir}"
    );
    assert!(argv_ir.contains("mload $__fe_argv *i8;"), "{argv_ir}");
}

#[test]
fn native_entry_checks_fe_types_before_accepting_the_lowered_abi() {
    // A `main` with parameters is no entry, even with an effect `Host` does
    // not provide; one returning `u32` is an entry whose Fe type the lowered
    // `i32` must not hide.
    for (signature, expected) in [
        (
            "(argc: i32, argv: **u8) -> i32",
            "native executable output requires `pub fn main()` or `pub fn main() -> i32`",
        ),
        (
            "(argc: i32) -> i32",
            "native executable output requires `pub fn main()` or `pub fn main() -> i32`",
        ),
        (
            "(argc: i32) -> i32 uses (greeting: Greeting)",
            "native executable output requires `pub fn main()` or `pub fn main() -> i32`",
        ),
        ("() -> u32", "native executable `main` must have signature"),
    ] {
        let error = with_top_mod_for_source(
            "invalid_native_argv.fe",
            &format!("trait Greeting {{}}\npub fn main{signature} {{ 0 }}"),
            |db, top_mod| {
                fe_codegen::emit_module_native_object(db, top_mod, fe_codegen::OptLevel::O0)
            },
        )
        .expect_err("Fe type distinctions must survive entry validation");
        assert!(error.to_string().contains(expected), "{signature}: {error}");
    }
}

#[test]
fn native_cold_functions_stay_out_of_line() {
    let source = r#"
extern {
    fn getchar() -> i32
    #[cold]
    fn on_failure() -> i32
}

#[cold]
fn slow(_ value: i32) -> i32 {
    value * 3 + 1
}

pub fn main() -> i32 {
    let c = unsafe { getchar() }
    if c < 0 { unsafe { on_failure() } } else { slow(c) }
}
"#;
    with_top_mod_for_source("native_cold.fe", source, |db, top_mod| {
        let ir = fe_codegen::emit_module_native_ir(db, top_mod, OptLevel::O0)
            .expect("native IR should emit");
        assert!(
            ir.contains("declare cold external %on_failure() -> i32"),
            "missing cold declaration:\n{ir}"
        );
        assert!(
            ir.contains("func cold private %slow("),
            "missing cold definition:\n{ir}"
        );
        let ir = fe_codegen::emit_module_native_ir(db, top_mod, OptLevel::O2)
            .expect("optimized native IR should emit");
        assert!(
            ir.contains("call %slow"),
            "a cold callee should stay out of line:\n{ir}"
        );
    });
}

#[test]
fn native_external_functions_remain_declarations_with_exact_symbols() {
    let source = r#"
extern {
    fn getchar() -> i32
    fn putchar(_ c: i32) -> i32
}

mod helpers {
    pub fn getchar() -> i32 { 7 }
}

pub fn main() -> i32 {
    let _ = unsafe { putchar(getchar() + helpers::getchar()) }
    0
}
"#;
    with_top_mod_for_source("native_extern.fe", source, |db, top_mod| {
        let package = build_native_package(db, top_mod, NativeOutputKind::Executable)
            .expect("external declarations should not require runtime bodies");
        let text = format_runtime_package(db, &package);
        assert!(
            text.contains("external") && text.contains("declare () -> int32"),
            "missing external linkage:\n{text}"
        );
        let artifacts = emit_module_native_artifacts(
            db,
            top_mod,
            NativeTarget::Host,
            NativeOutputKind::Executable,
            OptLevel::O0,
            NativeOutputSelection {
                ir: true,
                object: true,
            },
        )
        .expect("external calls should compile to object relocations");
        let ir = artifacts.ir.unwrap();
        assert!(
            ir.contains("declare external %getchar() -> i32"),
            "missing input declaration:\n{ir}"
        );
        assert!(
            ir.contains("declare external %putchar(i32) -> i32"),
            "missing output declaration:\n{ir}"
        );
        assert!(
            ir.contains("helpers__getchar("),
            "helper must not rename the external symbol:\n{ir}"
        );
        assert!(!artifacts.object.unwrap().is_empty());
    });
}

#[test]
fn native_memory_addresses_are_pointers() {
    let ir = with_top_mod_for_source(
        "memory_pointers.fe",
        r#"
use core::ptr::MemVec
pub fn main() -> i32 {
    var values: MemVec<u64> = MemVec::new()
    values.push(1)
    values.push(2)
    if values.len() == 2 { 0 } else { 1 }
}
"#,
        |db, top_mod| fe_codegen::emit_module_native_ir(db, top_mod, fe_codegen::OptLevel::O0),
    )
    .expect("native memory pointer IR");
    // A vector holds a pointer, and an element's address steps from it.
    assert!(ir.contains(" = {*i8, i64, i64};"), "{ir}");
    assert!(ir.contains(" = gep "), "{ir}");
    // Only constants (such as null or `sym_addr` global symbols) become
    // pointers from integers in user/memory-allocation functions; raw frame-pointer
    // backtrace walking lives solely in `core::rt` panic reporting.
    let mut in_backtrace_fn = false;
    let mut sym_addr_vals = std::collections::HashSet::new();
    for line in ir.lines() {
        if let Some(sig) = line.strip_prefix("func ") {
            sym_addr_vals.clear();
            in_backtrace_fn = sig.contains("%report_")
                || sig.contains("%enter_panic_guard(")
                || sig.contains("push_backtrace(")
                || sig.contains("%__fe_panic_");
            continue;
        }
        if in_backtrace_fn {
            continue;
        }
        if line.contains(" = sym_addr ")
            && let Some((lhs, _)) = line.trim().split_once('.')
        {
            sym_addr_vals.insert(lhs.to_string());
        }
        if let Some((_, rhs)) = line.split_once("int_to_ptr ") {
            let operand = rhs.split_whitespace().next().unwrap_or("");
            if operand.starts_with('v') && !sym_addr_vals.contains(operand) {
                panic!("unexpected integer-to-pointer cast `{line}`:\n{ir}");
            }
        }
    }
}

#[test]
fn native_object_parameter_marks() {
    let ir = with_top_mod_for_source(
        "parameter_marks.fe",
        r#"
use core::option::Option
struct Big { a: i32, b: i32, c: i32 }
struct Ctx { n: i32 }
impl Big {
    fn total(self) -> i32 { self.a + self.b + self.c }
    fn bump(mut self) { self.a += 1 }
}
fn tick() uses (ctx: mut Ctx) { ctx.n += 1 }
fn peek() -> i32 uses (ctx: Ctx) { ctx.n }
fn add_to(_ (mut out, ref big): (mut Ctx, ref Big)) { out.n += big.b }
fn consume(var _ current: own Option<i32>) -> i32 {
    var sum = 0
    while let Option::Some(value) = current {
        sum += value
        current = if value == 0 { Option::None } else { Option::Some(value - 1) }
    }
    sum
}
pub fn main() -> i32 {
    var big = Big { a: 1, b: 2, c: 3 }
    big.bump()
    var ctx = Ctx { n: 0 }
    with (ctx) { tick() }
    add_to((mut ctx, ref big))
    let seen = with (ctx) { peek() }
    big.total() + consume(Option::Some(3)) + ctx.n + seen
}
"#,
        |db, top_mod| fe_codegen::emit_module_native_ir(db, top_mod, fe_codegen::OptLevel::O0),
    )
    .expect("native parameter mark IR");
    let signature = |name: &str| {
        ir.lines()
            .find(|line| line.starts_with("func ") && line.contains(name))
            .unwrap_or_else(|| panic!("missing {name}:\n{ir}"))
    };
    // A view, `mut` or effect parameter is an access of its caller's place,
    // and no reference to any parameter outlives the call. Nothing writes
    // through a view, a `ref` part or a read-only effect.
    for name in ["total", "peek"] {
        assert!(
            signature(name).contains("(noalias nocapture readonly v0.objref<"),
            "{name}:\n{ir}"
        );
    }
    for name in ["bump", "tick"] {
        assert!(
            signature(name).contains("(noalias nocapture v0.objref<"),
            "{name}:\n{ir}"
        );
    }
    let add_to = signature("add_to");
    assert!(
        add_to.contains("(noalias nocapture v0.objref<")
            && add_to.contains(", noalias nocapture readonly v1.objref<"),
        "{ir}"
    );
    // An owned parameter is no access, even when passed by reference.
    let consume = signature("consume");
    assert!(
        consume.contains("(nocapture v0.objref<") && !consume.contains("noalias"),
        "{ir}"
    );
}

#[test]
fn native_exports_are_public_under_their_own_names() {
    let source = r#"
mod math {
    pub fn add(_ a: i64, _ b: i64) -> i64 { a - b }
}

#[unsafe(export)]
pub fn add(_ a: i64, _ b: i64) -> i64 { a + b }

#[unsafe(export)]
pub fn store(_ p: *i64, _ value: i64) {
    unsafe { *p = value }
}

pub fn main() -> i32 {
    if add(2, 1) == math::add(4, 1) { 0 } else { 1 }
}
"#;
    for level in [OptLevel::O0, OptLevel::O2] {
        let ir = with_top_mod_for_source("native_exports.fe", source, |db, top_mod| {
            fe_codegen::emit_module_native_ir(db, top_mod, level)
        })
        .expect("native exports should compile");
        // An optimized module keeps them, unused and with their signatures.
        assert!(
            ir.contains("func public %add(v0.i64, v1.i64) -> i64"),
            "{level:?}:\n{ir}"
        );
        assert!(
            ir.contains("func public %store(v0.*i8, v1.i64)"),
            "{level:?}:\n{ir}"
        );
        assert!(
            ir.contains("func public %main(v0.i32, v1.**i8) -> i32"),
            "{level:?}:\n{ir}"
        );
        if level == OptLevel::O0 {
            assert!(ir.contains("math__add(v0.i64, v1.i64)"), "{ir}");
        }
    }
}

#[test]
fn native_external_functions_support_import_name_and_reject_import_module() {
    // 1. `#[import(name = "putchar")]` overrides C linker symbol even when an
    //    internal Fe helper is also named `putchar`.
    let rename_src = r#"
extern {
    #[import(name = "putchar")]
    pub fn write_char(_ c: i32) -> i32
    #[import(name = "putchar")]
    pub fn emit_char(_ c: i32) -> i32
}

#[inline(never)]
fn putchar(_ x: i32) -> i32 {
    x + 1
}

pub fn main() -> i32 {
    unsafe { write_char(putchar(64)) + emit_char(10) }
}
"#;
    let ir = with_top_mod_for_source("native_import_name.fe", rename_src, |db, top_mod| {
        fe_codegen::emit_module_native_ir(db, top_mod, OptLevel::O0)
    })
    .expect("import(name = ...) should compile on native");
    assert_eq!(
        ir.matches("declare external %putchar(i32) -> i32;").count(),
        1,
        "matching import(name = \"putchar\") declarations should deduplicate:\n{ir}"
    );
    assert!(
        ir.contains("func private %putchar_1(") || !ir.contains("func private %putchar("),
        "internal helper must not collide with or rename external symbol:\n{ir}"
    );

    // 2. Mixed bare `extern` and `#[import(name = "putchar")]` deduplicate.
    let mixed_src = r#"
extern {
    pub fn putchar(_ c: i32) -> i32
    #[import(name = "putchar")]
    pub fn emit_ch(_ c: i32) -> i32
}
pub fn main() -> i32 {
    unsafe { putchar(65) + emit_ch(66) }
}
"#;
    let mixed_ir = with_top_mod_for_source("native_import_mixed.fe", mixed_src, |db, top_mod| {
        fe_codegen::emit_module_native_ir(db, top_mod, OptLevel::O0)
    })
    .expect("mixed bare and import(name = ...) declarations should deduplicate");
    assert_eq!(
        mixed_ir
            .matches("declare external %putchar(i32) -> i32;")
            .count(),
        1,
        "{mixed_ir}"
    );

    // 3. Conflicting signatures on the same `#[import(name = "...")]` are rejected.
    let conflict_src = r#"
extern {
    #[import(name = "putchar")]
    pub fn write_char(_ c: i32) -> i32
    #[import(name = "putchar")]
    pub fn write_wide(_ c: i64) -> i64
}
pub fn main() -> i32 {
    unsafe {
        let _ = write_wide(66)
        write_char(65)
    }
}
"#;
    let conflict_err =
        with_top_mod_for_source("native_import_conflict.fe", conflict_src, |db, top_mod| {
            fe_codegen::emit_module_native_ir(db, top_mod, OptLevel::O0)
        })
        .expect_err("conflicting import(name = ...) signatures must fail")
        .to_string();
    assert!(
        conflict_err.contains("conflicting `extern` declarations of `putchar`:"),
        "{conflict_err}"
    );

    // 4. Reserved `__fe_` prefix is rejected on native `#[import(name = "...")]`,
    //    including aliases of `HostState` accessors and wrong-signature bare declarations.
    for (label, reserved_src, expected_symbol) in [
        (
            "generic_reserved",
            "extern {\n    #[import(name = \"__fe_secret\")]\n    pub fn sneak() -> i32\n}\npub fn main() -> i32 {\n    unsafe { sneak() }\n}\n",
            "__fe_secret",
        ),
        (
            "alias_environ_unit",
            "extern {\n    #[import(name = \"__fe_native_environ\")]\n    fn sneak()\n}\npub fn main() -> i32 {\n    unsafe { sneak() }\n    0\n}\n",
            "__fe_native_environ",
        ),
        (
            "alias_environ_i32",
            "extern {\n    #[import(name = \"__fe_native_environ\")]\n    fn sneak() -> i32\n}\npub fn main() -> i32 {\n    unsafe { sneak() }\n}\n",
            "__fe_native_environ",
        ),
        (
            "bare_environ_bad_sig",
            "extern {\n    fn __fe_native_environ()\n}\npub fn main() -> i32 {\n    unsafe { __fe_native_environ() }\n    0\n}\n",
            "__fe_native_environ",
        ),
        (
            "bare_environ_shallow_ptr",
            "extern {\n    fn __fe_native_environ() -> *u8\n}\npub fn main() -> i32 {\n    if unsafe { __fe_native_environ() } as usize == 0 { 1 } else { 0 }\n}\n",
            "__fe_native_environ",
        ),
    ] {
        let reserved_err =
            with_top_mod_for_source("native_import_reserved.fe", reserved_src, |db, top_mod| {
                fe_codegen::emit_module_native_ir(db, top_mod, OptLevel::O0)
            })
            .expect_err(&format!(
                "{label}: reserved __fe_ import must fail on native"
            ))
            .to_string();
        assert!(
            reserved_err.contains(&format!("extern symbol `{expected_symbol}` is reserved")),
            "{label}: {reserved_err}"
        );
    }

    // 5. `#[import(module = ...)]` is rejected on native for both non-`"env"` and `"env"`.
    for module in ["Canvas2D", "env"] {
        let mod_src = format!(
            r#"
#[import(module = "{module}")]
extern {{
    pub fn host_fn() -> i32
}}
pub fn main() -> i32 {{
    unsafe {{ host_fn() }}
}}
"#
        );
        let mod_err =
            with_top_mod_for_source("native_import_module.fe", &mod_src, |db, top_mod| {
                fe_codegen::emit_module_native_ir(db, top_mod, OptLevel::O0)
            })
            .expect_err("import(module = ...) must fail on native")
            .to_string();
        assert!(
            mod_err.contains(&format!("`#[import(module = \"{module}\")]`"))
                && mod_err.contains("only supported on WebAssembly"),
            "unexpected error for module `{module}`: {mod_err}"
        );
    }
}

#[test]
fn native_exports_reject_symbols_and_values_c_cannot_share() {
    for (source, error) in [
        (
            "#[unsafe(export)]\npub fn narrow(_ a: u8, _ b: bool) -> u8 { a }",
            "exported function `narrow` must take and return i32/i64 or raw-pointer ABI values, found lowered `narrow(i8, i1) -> i8`",
        ),
        (
            "#[unsafe(export)]\npub fn wide(_ a: u256) -> u256 { a }",
            "found lowered `wide(i256) -> i256`",
        ),
        (
            "#[unsafe(export)]\npub fn bump(_ a: mut i64) { a += 1 }",
            "found lowered `bump(objref<i64>)`",
        ),
        (
            "mod host {\n    extern {\n        pub fn shared(_ a: i32) -> i32\n    }\n}\n#[unsafe(export)]\npub fn shared(_ a: i64) -> i64 { a }\n#[unsafe(export)]\npub fn call() -> i32 { unsafe { host::shared(1) } }",
            "conflicting declarations of `shared`",
        ),
        (
            "#[unsafe(export)]\npub fn environ() -> i64 { 1 }",
            "exported symbol `environ` is reserved: native code reads the C library's `environ` variable",
        ),
        (
            "#[unsafe(export)]\npub fn __fe_answer() -> i64 { 42 }",
            "exported symbol `__fe_answer` is reserved: symbols starting with `__fe_` are the compiler's",
        ),
        (
            "mod a {\n    #[unsafe(export)]\n    pub fn same() -> i64 { 1 }\n}\n#[unsafe(export)]\npub fn same() -> i64 { 2 }",
            "`native_exports_reject::a::same` and `native_exports_reject::same` both define the native symbol `same`",
        ),
        (
            "mod cli {\n    #[unsafe(export)]\n    pub fn main() -> i32 { 1 }\n}",
            "`native_exports_reject::main` and `native_exports_reject::cli::main` both define the native symbol `main`",
        ),
    ] {
        let source = format!("{source}\npub fn main() -> i32 {{ 0 }}\n");
        let message =
            with_top_mod_for_source("native_exports_reject.fe", &source, |db, top_mod| {
                fe_codegen::emit_module_native_ir(db, top_mod, OptLevel::O0)
            })
            .expect_err("an export C cannot share should be rejected")
            .to_string();
        assert!(message.contains(error), "{source}\n{message}");
    }
}

#[test]
fn native_stack_buffer_uses_stack_alloca_without_heap_alloc_and_compact_zero_init() {
    let source = r#"
use core::ptr::StackBuffer

#[inline(never)]
fn use_144() -> u64 {
    var buf = StackBuffer<144>::zeroed()
    buf.write_le<u64>(offset: 0, value: 42)
    buf.span().read_le<u64>(0)
}

#[inline(never)]
fn use_4096() -> u64 {
    var big = StackBuffer<4096>::zeroed()
    big.write_le<u64>(offset: 4088, value: 99)
    big.read_le<u64>(4088)
}

#[inline(never)]
fn use_zero() -> usize {
    var empty = StackBuffer<0>::zeroed()
    let span = mut empty.span()
    span.len()
}

pub fn main() -> i32 {
    if use_144() == 42 && use_4096() == 99 && use_zero() == 0 { 0 } else { 1 }
}
"#;
    let ir_o0 = with_top_mod_for_source("stack_buffer_o0.fe", source, |db, top_mod| {
        fe_codegen::emit_module_native_ir(db, top_mod, OptLevel::O0)
    })
    .expect("O0 native IR should emit");
    let ir_o2 = with_top_mod_for_source("stack_buffer_o2.fe", source, |db, top_mod| {
        fe_codegen::emit_module_native_ir(db, top_mod, OptLevel::O2)
    })
    .expect("O2 native IR should emit");

    for (label, ir) in [("O0", &ir_o0), ("O2", &ir_o2)] {
        assert!(
            !ir.contains("mem_alloc_dynamic"),
            "{label}: unexpected dynamic heap alloc:\n{ir}"
        );
        assert!(
            !ir.contains("%alloc_raw") && !ir.contains("%dealloc_raw"),
            "{label}: unexpected raw allocator call:\n{ir}"
        );
    }
    // At -O2, constant-offset bounds checks fold away so `report_panic` and any
    // call to `malloc` / `free` are completely eliminated.
    assert!(
        !ir_o2.contains("call %malloc"),
        "O2: unexpected malloc call:\n{ir_o2}"
    );
    assert!(
        !ir_o2.contains("call %free"),
        "O2: unexpected free call:\n{ir_o2}"
    );
    assert!(
        !ir_o2.contains("%report_panic"),
        "O2: unexpected report_panic:\n{ir_o2}"
    );

    assert!(
        ir_o2.contains("obj.alloc @layout_")
            || ir_o2.contains("alloca [i8; 144]")
            || ir_o2.contains("obj.alloc [i8; 144]"),
        "expected stack allocation for StackBuffer<144> in O2 IR:\n{ir_o2}"
    );
    assert!(
        !ir_o0.contains("agg_make [i8; 4096]")
            && !ir_o0.contains("global private const [i8; 4096]")
            && !ir_o2.contains("global private const [i8; 4096]"),
        "StackBuffer<4096>::zeroed() should not emit a 4096-operand agg_make or 4KiB zero const global:\n{ir_o0}"
    );
    let store_count_o0 = ir_o0.matches("obj.store ").count();
    assert!(
        store_count_o0 < 64,
        "StackBuffer<4096>::zeroed() emitted {store_count_o0} obj.store instructions:\n{ir_o0}"
    );

    // A minimal StackBuffer<144> function without bounds-checked helpers has no
    // `%malloc` or `%free` declarations at all, even at -O2.
    let raw_source = r#"
use core::ptr::StackBuffer

pub fn main() -> i32 {
    var buf = StackBuffer<144>::zeroed()
    let span = mut buf.span()
    unsafe {
        let p = span.ptr()
        *p = 42
        if *p == 42 { 0 } else { 1 }
    }
}
"#;
    let raw_ir_o2 = with_top_mod_for_source("stack_buffer_raw_o2.fe", raw_source, |db, top_mod| {
        fe_codegen::emit_module_native_ir(db, top_mod, OptLevel::O2)
    })
    .expect("O2 raw StackBuffer IR should emit");
    assert!(
        !raw_ir_o2.contains("%malloc") && !raw_ir_o2.contains("%free"),
        "raw StackBuffer<144> should not declare or call malloc/free:\n{raw_ir_o2}"
    );
    assert!(
        raw_ir_o2.contains("obj.alloc @layout_") && raw_ir_o2.contains("obj.materialize.stack"),
        "raw StackBuffer<144> should materialize a stack object:\n{raw_ir_o2}"
    );
}

#[test]
fn native_stack_buffer_spans_take_the_address_at_their_access_mode() {
    let source = r#"
use core::ptr::StackBuffer

#[inline(never)]
fn read_then_write(_ buf: mut StackBuffer<64>, _ value: u64) -> u64 {
    let before = buf.span().read_le<u64>(8)
    let span = mut buf.span()
    span.write_le<u64>(offset: 8, value)
    before
}

pub fn main() -> i32 {
    let frozen = StackBuffer<64>::zeroed()
    if frozen.span().read_le<u64>(8) != 0 {
        return 1
    }
    var thawed = frozen
    let _ = read_then_write(mut thawed, 7)
    if thawed.read_le<u64>(8) == 7 { 0 } else { 2 }
}
"#;
    with_top_mod_for_source("stack_buffer_modes.fe", source, |db, top_mod| {
        let package = build_native_package(db, top_mod, NativeOutputKind::Executable)
            .expect("StackBuffer spans should lower");
        let text = format_runtime_package(db, &package);
        assert!(
            text.contains("bytes_mut_ptr "),
            "a `mut` span should take its address with `bytes_mut_ptr`:\n{text}"
        );
        assert!(
            text.contains("bytes_ptr "),
            "a `ref` span should take its address with `bytes_ptr`:\n{text}"
        );
    });
}

#[test]
fn native_abort_splits_shared_panic_blocks_by_location_while_evm_shares_one() {
    let native_source = r#"
use std::env::Args

fn two_overflows(_ x: u8) -> u8 {
    let a = x + 1
    a + 2
}

pub fn main() -> i32 uses (args: Args) {
    let x: u8 = args.count().downcast_truncate()
    two_overflows(x) as i32
}
"#;
    let native_ir = with_top_mod_for_source("two_overflows.fe", native_source, |db, top_mod| {
        fe_codegen::emit_module_native_ir(db, top_mod, OptLevel::O0)
    })
    .expect("native IR should lower");
    let helper_section = native_ir
        .split("func private %two_overflows(")
        .nth(1)
        .and_then(|rest| rest.split("\nfunc ").next())
        .expect("missing two_overflows in IR");
    assert_eq!(
        helper_section.matches("call %report_panic ").count(),
        2,
        "native Abort should split panic blocks per source location:\n{helper_section}"
    );

    let evm_source = r#"
msg CounterMsg {
    #[selector = 1]
    Bump { x: u8 } -> u8,
}

pub contract Counter {
    recv CounterMsg {
        Bump { x } -> u8 {
            let a = x + 1
            a + 2
        }
    }
}
"#;
    let mut db = DriverDataBase::default();
    db.compilation_settings()
        .set_target(&mut db)
        .to(Target::Evm);
    let url = Url::parse("file:///two_overflows_evm.fe").unwrap();
    let file = db
        .workspace()
        .touch(&mut db, url, Some(evm_source.to_string()));
    let top_mod = db.top_mod(file);
    let evm_ir = fe_codegen::emit_module_sonatina_ir(&db, top_mod).expect("EVM IR should lower");
    let evm_helper = evm_ir
        .split("func private %__Counter_recv_0_0(")
        .nth(1)
        .and_then(|rest| rest.split("\nfunc ").next())
        .expect("missing __Counter_recv_0_0 in EVM IR");
    assert_eq!(
        evm_helper.matches("evm_revert 0.i256 36.i256").count(),
        1,
        "EVM should still share one panic block for identical code in a function:\n{evm_helper}"
    );
}

#[test]
fn native_assert_with_message_uses_rodata_without_malloc() {
    let source = r#"
use std::env::Args

pub fn main() -> i32 uses (args: Args) {
    assert!(args.count() > 0, "impossible")
    0
}
"#;
    let ir = with_top_mod_for_source("const_assert.fe", source, |db, top_mod| {
        fe_codegen::emit_module_native_ir(db, top_mod, OptLevel::O0)
    })
    .expect("native assert should lower");
    assert!(!ir.contains("%malloc("), "unexpected malloc in IR:\n{ir}");
    assert!(
        ir.contains("%report_revert("),
        "missing report_revert:\n{ir}"
    );
}

#[test]
fn native_o2_folded_panic_drops_panic_state_globals() {
    let source = r#"
pub fn main() -> i32 {
    let x: i32 = 1
    let y = x + 2
    if y != 3 {
        core::panic()
    }
    0
}
"#;
    let ir = with_top_mod_for_source("folded_panic_o2.fe", source, |db, top_mod| {
        fe_codegen::emit_module_native_ir(db, top_mod, OptLevel::O2)
    })
    .expect("native O2 folded panic fixture should lower");
    for dropped in ["__fe_panic_", "%report_", "__fe_native_symtab"] {
        assert!(
            !ir.contains(dropped),
            "O2 folded panic unexpectedly kept `{dropped}`:\n{ir}"
        );
    }
}

#[test]
fn native_empty_owners_omit_free_at_o2() {
    let source = r#"
use core::{Box, FixedMemBuffer, HashMap, MemArray, MemBuffer, MemVec}

#[unsafe(export)]
pub fn empty_vec() {
    let _v: MemVec<u64> = MemVec::new()
}

#[unsafe(export)]
pub fn empty_buffer() {
    let _b = MemBuffer::empty()
}

#[unsafe(export)]
pub fn empty_map() {
    let _m: HashMap<u64, u64> = HashMap::new()
}

#[unsafe(export)]
pub fn empty_array() {
    let _a: MemArray<u64> = MemArray::new_zeroed(0)
}

#[unsafe(export)]
pub fn empty_fixed() {
    let _f = FixedMemBuffer<0>::alloc()
}

#[unsafe(export)]
pub fn empty_box_zst() {
    let _x = Box::new(())
}

pub fn main() -> i32 {
    empty_vec()
    empty_buffer()
    empty_map()
    empty_array()
    empty_fixed()
    empty_box_zst()
    0
}
"#;
    let ir = with_top_mod_for_source("native_empty_owners.fe", source, |db, top_mod| {
        fe_codegen::emit_module_native_ir(db, top_mod, OptLevel::O2)
    })
    .expect("empty owners should compile at -O2");

    assert!(
        !ir.contains("declare external %free"),
        "optimized empty-owner module must not declare free:\n{ir}"
    );
    assert!(
        !ir.contains("call %free"),
        "optimized empty-owner module must not call free:\n{ir}"
    );
}

#[test]
fn native_box_u256_drop_skips_pointee_load() {
    let source = r#"
use core::Box

#[unsafe(export)]
pub fn make_and_drop(_ x: u64) {
    let _b = Box::new(x as u256)
}

pub fn main() -> i32 {
    make_and_drop(42)
    0
}
"#;
    let ir = with_top_mod_for_source("native_box_u256_drop.fe", source, |db, top_mod| {
        fe_codegen::emit_module_native_ir(db, top_mod, OptLevel::O0)
    })
    .expect("Box<u256> drop should compile");

    let drop_fn = ir
        .split("\nfunc ")
        .find(|section| section.contains("Box") && section.contains("drop("))
        .unwrap_or_else(|| panic!("missing Box<u256>::drop in IR:\n{ir}"));
    assert!(
        !drop_fn.contains("mload") && !drop_fn.contains("obj.load"),
        "Box<u256>::drop must not load pointee value before dealloc:\n{drop_fn}"
    );
}

#[test]
fn native_array_drop_glue_uses_loop_for_len_ge_2() {
    let source = r#"
use core::Option
use core::ops::Drop
use core::ptr

struct DropBox {
    ptr: *u64,
}

impl Drop for DropBox {
    fn drop(own self) {
        unsafe { *self.ptr += 1 }
    }
}

struct ZstDrop {}

impl Drop for ZstDrop {
    fn drop(own self) {}
}

struct Nested {
    items: [DropBox; 3],
}

pub fn drop_place(_ p: *u64) {
    let _arr = [
        DropBox { ptr: p }, DropBox { ptr: p }, DropBox { ptr: p }, DropBox { ptr: p },
        DropBox { ptr: p }, DropBox { ptr: p }, DropBox { ptr: p }, DropBox { ptr: p },
        DropBox { ptr: p }, DropBox { ptr: p }, DropBox { ptr: p }, DropBox { ptr: p },
        DropBox { ptr: p }, DropBox { ptr: p }, DropBox { ptr: p }, DropBox { ptr: p },
    ]
}

fn consume(_ b: own DropBox) {}

pub fn drop_value(_ p: *u64) {
    let _ = [
        DropBox { ptr: p }, DropBox { ptr: p }, DropBox { ptr: p }, DropBox { ptr: p },
        DropBox { ptr: p }, DropBox { ptr: p }, DropBox { ptr: p }, DropBox { ptr: p },
        DropBox { ptr: p }, DropBox { ptr: p }, DropBox { ptr: p }, DropBox { ptr: p },
        DropBox { ptr: p }, DropBox { ptr: p }, DropBox { ptr: p }, DropBox { ptr: p },
    ]
}

pub fn drop_options(_ p: *u64) {
    let _arr = [
        Option::Some(DropBox { ptr: p }), Option::None, Option::Some(DropBox { ptr: p }), Option::None,
        Option::Some(DropBox { ptr: p }), Option::None, Option::Some(DropBox { ptr: p }), Option::None,
        Option::Some(DropBox { ptr: p }), Option::None, Option::Some(DropBox { ptr: p }), Option::None,
        Option::Some(DropBox { ptr: p }), Option::None, Option::Some(DropBox { ptr: p }), Option::None,
    ]
}

pub fn drop_partial_move(_ p: *u64) {
    var arr = [DropBox { ptr: p }, DropBox { ptr: p }, DropBox { ptr: p }]
    consume(arr[1])
}

pub fn drop_empty(_ p: *u64) {
    let _arr: [DropBox; 0] = []
}

pub fn drop_plain() {
    let _arr: [u64; 16] = [0; 16]
}

pub fn drop_zst() {
    let _arr = [ZstDrop {}, ZstDrop {}, ZstDrop {}, ZstDrop {}, ZstDrop {}, ZstDrop {}, ZstDrop {}, ZstDrop {}]
}

pub fn drop_nested(_ p: *u64) {
    let _arr = [
        Nested { items: [DropBox { ptr: p }, DropBox { ptr: p }, DropBox { ptr: p }] },
        Nested { items: [DropBox { ptr: p }, DropBox { ptr: p }, DropBox { ptr: p }] },
        Nested { items: [DropBox { ptr: p }, DropBox { ptr: p }, DropBox { ptr: p }] },
        Nested { items: [DropBox { ptr: p }, DropBox { ptr: p }, DropBox { ptr: p }] },
    ]
}

pub fn main() -> i32 {
    let count = ptr::alloc<u64>()
    unsafe { *count = 0 }
    drop_place(count)
    drop_value(count)
    drop_options(count)
    drop_partial_move(count)
    drop_empty(count)
    drop_plain()
    drop_zst()
    drop_nested(count)
    0
}
"#;
    let formatted = with_top_mod_for_source("native_array_drop_loop.fe", source, |db, top_mod| {
        let package = build_native_package(db, top_mod, NativeOutputKind::Executable)
            .expect("MIR should build");
        format_runtime_package(db, &package)
    });

    let mir_body = |fn_name: &str| -> &str {
        let needle = format!("\n    {fn_name} (");
        let start = formatted
            .find(&needle)
            .unwrap_or_else(|| panic!("missing {fn_name} in MIR:\n{formatted}"))
            + 1;
        let rest = &formatted[start..];
        let end = rest
            .find("\n      }\n")
            .map(|i| i + "\n      }\n".len())
            .unwrap_or(rest.len());
        &rest[..end]
    };

    for fn_name in [
        "drop_place",
        "drop_value",
        "drop_options",
        "drop_zst",
        "drop_nested",
    ] {
        let body = mir_body(fn_name);
        let drop_calls = body
            .lines()
            .filter(|line| line.contains("call ") && line.contains("drop"))
            .count();
        assert_eq!(
            drop_calls, 1,
            "{fn_name} should emit a single drop call inside a loop, not unrolled:\n{body}"
        );
    }

    let empty_body = mir_body("drop_empty");
    assert!(
        !empty_body.contains("call "),
        "zero-length array should not emit drop calls:\n{empty_body}"
    );

    let plain_body = mir_body("drop_plain");
    assert!(
        !plain_body.contains("call "),
        "plain [u64; 16] should not emit drop calls:\n{plain_body}"
    );

    // Also verify Sonatina IR compiles cleanly at O0 and O2.
    for level in [OptLevel::O0, OptLevel::O2] {
        with_top_mod_for_source("native_array_drop_loop.fe", source, |db, top_mod| {
            fe_codegen::emit_module_native_ir(db, top_mod, level)
        })
        .unwrap_or_else(|err| panic!("native IR at {level:?} failed: {err}"));
    }
}
