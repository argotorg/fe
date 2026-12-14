pub mod class;
pub(crate) mod code_region;
pub mod ir;
pub mod layout_utils;
pub mod lower;
pub(crate) mod object_name;
pub(crate) mod package;
pub mod place;
pub mod pretty;
pub(crate) mod root_effects;
pub mod stable_key;
pub(crate) mod synthetic;

pub use ir::*;
pub use layout_utils::*;
pub use lower::*;
pub use object_name::{IngotContract, ingot_contracts};
pub(crate) use package::runtime_instance_display_name;
pub use package::{
    LowerError, NativeOutputKind, NativeRuntimeFunc, TestFunc, WASM_ALLOCATOR_EXPORTS,
    WASM_MEMORY_EXPORT, WasmExport, WasmExportPackage, WasmParamShape, WasmResultShape,
    build_ingot_module_runtime_package, build_native_package, build_native_test_runtime_package,
    build_runtime_package, build_symbolic_test_runtime_package, build_test_runtime_package,
    build_wasm_export_package, build_wasm_test_runtime_package, collect_test_funcs, exported_funcs,
    runtime_instance_stable_key, runtime_instance_symbol_key, wasm_exports,
};
pub use pretty::{
    format_runtime_body, format_runtime_body_excerpt, format_runtime_package,
    format_runtime_verify_failure,
};
