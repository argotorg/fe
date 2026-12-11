mod backend;
pub mod debug;
mod function_symbols;
mod runtime_package;
mod sonatina;
mod test_output;
pub mod trace;

pub use backend::OptLevel;
pub use debug::{
    BytecodeDebugError, BytecodePcRange, BytecodeSourceMapEntry, BytecodeSourceMapEntryKind,
};
#[cfg(feature = "cranelift")]
pub use mir::NativeOutputKind;
pub use sonatina::{
    LowerError, SonatinaBytecodeOptions, SonatinaContractBytecode, SonatinaTestOptions,
    compile_runtime_package_sonatina, emit_ingot_sonatina_bytecode,
    emit_ingot_sonatina_bytecode_with_observability, emit_ingot_sonatina_bytecode_with_options,
    emit_ingot_sonatina_ir, emit_ingot_sonatina_ir_optimized,
    emit_ingot_sonatina_ir_optimized_with_runs, emit_module_sonatina_bytecode,
    emit_module_sonatina_bytecode_with_observability, emit_module_sonatina_bytecode_with_options,
    emit_module_sonatina_ir, emit_module_sonatina_ir_optimized,
    emit_module_sonatina_ir_optimized_with_runs, emit_runtime_package_sonatina_ir,
    emit_runtime_package_sonatina_ir_optimized,
    emit_runtime_package_sonatina_ir_optimized_with_runs, emit_test_suite_sonatina,
    validate_module_sonatina_ir,
};
#[cfg(feature = "cranelift")]
pub use sonatina::{
    NativeArtifacts, NativeOutputSelection, NativeTarget, NativeTestEntry, NativeTestSuite,
    emit_module_native_artifacts, emit_module_native_ir, emit_module_native_object,
    emit_test_suite_native,
};
#[cfg(feature = "wasm")]
pub use sonatina::{
    WASM_HOST_CONTRACT_VERSION, WASM_REPLY_TYPE, WASM_TEXT_TYPE, WasmArtifacts, WasmExportInfo,
    WasmOutputSelection, WasmParamInfo, WasmTestModule, emit_module_wasm_artifacts, emit_test_wasm,
};
pub use test_output::{ExpectedRevert, TestMetadata, TestSuiteOutput, parse_expected_revert};
