mod host_state;
mod memory_reference;
mod native_panic;

#[cfg(test)]
mod tests;

pub(crate) use host_state::HostState;
#[cfg(any(feature = "cranelift", feature = "wasm"))]
pub(super) use host_state::finalize_panic_state_accessors;
use memory_reference::{MemoryReference, ReferentLayout};
pub(super) use native_panic::NativePanics;
use native_panic::{COMPILER_SYMBOL_PREFIX, NativePanic};
use std::collections::BTreeMap;
use std::collections::hash_map::DefaultHasher;
use std::hash::{Hash, Hasher};
use std::mem;
use std::sync::Arc;

use common::InputDb;
use common::diagnostics::SpanKind;
use common::ingot::IngotKind;
use common::origin::OriginExportKey;
use common::{compilation::Target, layout::StorageLane};
use driver::DriverDataBase;
use hir::{
    analysis::{
        semantic::{FieldIndex, SemOrigin},
        ty::{AddressSpace, ty_check::BodyOwner},
    },
    hir_def::{ArithBinOp, BinOp, CompBinOp, Func, LogicalBinOp, UnOp},
    projection::IndexSource,
    span::lazy_spans::{LazyExprSpan, LazySpan, LazyStmtSpan},
};
use mir::runtime::{
    RefKind,
    place::{is_packed_newtype, ref_lane},
    stable_key::{ingot_component_for_scope, module_path_components_for_scope},
};
use mir::{
    ArrayLayout, BorrowAccess, ConstNode, ConstRegionId, ConstScalar, FieldPlacement,
    IntrinsicArithBinOp, Layout, LayoutId, NativeRuntimeFunc, OverflowBinOp, RBlock, RBlockId,
    RExpr, RLocalId, RStmt, RTerminator, ResolvedPlaceElem, ResolvedPlaceRootKind, RuntimeBody,
    RuntimeBuiltin, RuntimeClass, RuntimeFunction, RuntimeInlineHint, RuntimeInstance,
    RuntimeLinkage, RuntimeLocalRoot, RuntimeMemoryLayout, RuntimePackage, RuntimePlace,
    RuntimeSyntheticSpec, ScalarClass, ScalarRepr, StructLayout, TrapKind, VariantId,
    WasmParamShape, WasmResultShape, instance::RuntimeInstanceSource, resolve_runtime_place,
    runtime_param_accesses, scalar_raw_memory_size_bytes,
};
use rustc_hash::{FxHashMap, FxHashSet};
use smallvec1::{SmallVec, smallvec};
use sonatina_codegen::cfg_edit::CfgEditor;
use sonatina_ir::{
    BlockId, GlobalVariableData, GlobalVariableRef, HasInst, I256, Immediate, InstExt, InstId,
    InstSetBase, Linkage, Module, Signature, Type, Value, ValueId,
    builder::{FunctionBuilder, ModuleBuilder, ObjectBuilder, Variable},
    func_cursor::InstInserter,
    inst::{
        arith::{Add, Mul, Sar, Sdiv, Shl, Shr, Smod, Sub, Udiv, Umod},
        cast::{Bitcast, IntToPtr, PtrToInt, Sext, Trunc, Zext},
        cmp::{Eq, Gt, IsZero, Lt, Ne, Slt},
        control_flow::{Br, BrTable, Call, Jump, Phi, PhiArgs, Return, Unreachable},
        data::{
            AggMake, Alloca, BlackBox, ConstIndex, ConstLoad, ConstProj, ConstRef,
            EnumAssertVariant, EnumAssertVariantRef, EnumExtract, EnumGetTag, EnumIsVariant,
            EnumMake, EnumProj, EnumSetTag, EnumTag, EnumWriteVariant, ExtractValue, Gep, Memcopy,
            Memzero, Mload, Mstore, ObjAlloc, ObjFromPtr, ObjIndex, ObjLoad, ObjMaterializeStack,
            ObjProj, ObjStore, Sha256Compress, SymAddr, SymSize, SymbolRef,
        },
        downcast,
        evm::{
            EvmAddMod, EvmAddress, EvmBalance, EvmBaseFee, EvmBlobBaseFee, EvmBlobHash,
            EvmBlockHash, EvmByte, EvmCall, EvmCallValue, EvmCalldataCopy, EvmCalldataLoad,
            EvmCalldataSize, EvmCaller, EvmChainId, EvmCodeCopy, EvmCodeLoad, EvmCodeSize,
            EvmCoinBase, EvmCreate, EvmCreate2, EvmDelegateCall, EvmExp, EvmExtCodeCopy,
            EvmExtCodeHash, EvmExtCodeSize, EvmGas, EvmGasLimit, EvmGasPrice, EvmInvalid,
            EvmKeccak256, EvmKeccak256Words, EvmLog0, EvmLog1, EvmLog2, EvmLog3, EvmLog4,
            EvmMalloc, EvmMcopy, EvmMloadBytes, EvmMsize, EvmMstore8, EvmMulMod, EvmNumber,
            EvmOrigin, EvmPrevRandao, EvmReturn, EvmReturnCode, EvmReturnDataCopy,
            EvmReturnDataSize, EvmRevert, EvmSdiv, EvmSelfBalance, EvmSelfDestruct, EvmSignExtend,
            EvmSload, EvmSmod, EvmSstore, EvmStaticCall, EvmStop, EvmTimestamp, EvmTload,
            EvmTstore, EvmUdiv, EvmUmod,
        },
        logic::{And, Bswap, Clz, Ctz, Not, Or, Xor},
    },
    isa::Isa,
    module::{FuncHints, FuncRef, ModuleCtx},
    object::EmbedSymbol,
    types::{CompoundType, EnumReprHint, EnumVariantRef, VariantData},
};
use sonatina_triple::Architecture;

use super::LowerError;
use crate::function_symbols::{
    FunctionSymbolInput, assign_function_symbols, sanitize_ident_segment,
};

// Sonatina's EVM calling convention can carry at most 16 arguments.
const MAX_DIRECT_CALL_ARGS: usize = 16;

/// The C routines the WebAssembly backend implements itself, so a module
/// can't export them.
const WASM_RUNTIME_ROUTINES: [&str; 4] = ["malloc", "free", "memmove", "memcpy"];

const PANIC_OVERFLOW: u64 = 0x11;
const PANIC_DIVISION_BY_ZERO: u64 = 0x12;
const PANIC_INVALID_ENUM_TAG: u64 = 0x21;
const PANIC_INDEX_OUT_OF_BOUNDS: u64 = 0x32;

macro_rules! define_lowering_inst_set {
    ($($inst:ty),+ $(,)?) => {
        pub(super) trait LoweringInstSet: InstSetBase $(+ HasInst<$inst>)+ {}

        impl<T> LoweringInstSet for T where T: InstSetBase $(+ HasInst<$inst>)+ {}
    };
}

define_lowering_inst_set!(
    Add,
    Mul,
    Sar,
    Shl,
    Shr,
    Sub,
    Bitcast,
    IntToPtr,
    PtrToInt,
    Sext,
    Trunc,
    Zext,
    Eq,
    Gt,
    IsZero,
    Lt,
    Ne,
    Slt,
    Br,
    BrTable,
    Call,
    Jump,
    Phi,
    Return,
    Unreachable,
    AggMake,
    Alloca,
    ConstIndex,
    ConstLoad,
    ConstProj,
    ConstRef,
    EnumAssertVariant,
    EnumAssertVariantRef,
    EnumExtract,
    EnumGetTag,
    EnumIsVariant,
    EnumMake,
    EnumProj,
    EnumSetTag,
    EnumTag,
    EnumWriteVariant,
    ExtractValue,
    Gep,
    Memcopy,
    Memzero,
    Mload,
    Mstore,
    ObjAlloc,
    ObjIndex,
    ObjLoad,
    ObjMaterializeStack,
    ObjFromPtr,
    ObjProj,
    ObjStore,
    SymAddr,
    SymSize,
    And,
    Bswap,
    Clz,
    Ctz,
    Not,
    Or,
    Xor,
);

/// The shortest constant byte string written to memory with one code copy
/// rather than a store per word. Below three words, word stores are about as
/// small, and smaller when the words are mostly zeros.
const MIN_CODE_COPY_BYTES: usize = 96;

/// Fe's EVM fixed memory region is `[0x00, 0x40)`: the `[0x00, 0x20)`
/// `init_abi -> init_root` immutable-pointer handoff and `[0x00, 0x24)` panic
/// revert payloads, strictly below Sonatina's backend-owned `0x40..0x60` and
/// `0x80..0xa0` slots.
const FE_EVM_FIXED_MEMORY_LIMIT: u32 = 0x40;

/// The module context Fe lowers into. An EVM module declares Fe's fixed memory
/// region, which the verifier checks constant addresses against and the
/// backend keeps its static arena above (Sonatina `docs/memory.md`, E2).
pub(super) fn fe_module_ctx(isa: &impl Isa) -> ModuleCtx {
    let ctx = ModuleCtx::new(isa);
    if ctx.triple.architecture == Architecture::Evm {
        ctx.with_evm_fixed_memory_limit(FE_EVM_FIXED_MEMORY_LIMIT)
    } else {
        ctx
    }
}

pub(super) fn compile_runtime_package_sonatina(
    db: &DriverDataBase,
    package: &RuntimePackage<'_>,
) -> Result<Module, LowerError> {
    let isa = super::create_evm_isa();
    compile_runtime_package_sonatina_for_isa(db, package, &isa, true, &[], NativePanics::Trap)
        .map(|(module, _)| module)
}

/// Lowers a package holding a single object whose external embeds are
/// replaced by already compiled code.
///
/// Each `external_code` entry maps an embedded `(object, section)` to its
/// final bytes. The bytes are placed in the embedding section as constant data,
/// and code region offset/length builtins that name the embedded section
/// resolve to that data. The embedded object's functions are not part of this
/// module, so module-wide optimizations over the embedding object cannot change
/// the code that gets embedded.
///
/// With `origins`, each instruction records the runtime MIR statement it
/// lowers, for trace views.
pub(super) fn compile_runtime_package_sonatina_with_external_code(
    db: &DriverDataBase,
    package: &RuntimePackage<'_>,
    external_code: &[((String, mir::RuntimeSectionName), Vec<u8>)],
    origins: bool,
) -> Result<Module, LowerError> {
    let isa = super::create_evm_isa();
    let builder = ModuleBuilder::new(fe_module_ctx(&isa));
    let mut lowerer = ModuleLowerer::new(
        db,
        builder,
        isa.inst_set(),
        package,
        &[],
        &[],
        NativePanics::Trap,
        origins,
    )?;
    lowerer.declare_functions()?;
    lowerer.lower_const_regions()?;
    lowerer.declare_external_code(external_code);
    lowerer.lower_bodies()?;
    lowerer.declare_objects()?;
    Ok(lowerer.finish().0)
}

fn is_native_architecture(architecture: Architecture) -> bool {
    // WebAssembly is lowered like the native targets: one linear memory, no
    // revert data and no EVM instructions.
    #[cfg(feature = "wasm")]
    if architecture == Architecture::Wasm32 {
        return true;
    }
    matches!(
        architecture,
        Architecture::X86_64 | Architecture::Aarch64 | Architecture::Riscv64im
    )
}

pub(super) fn compile_runtime_package_sonatina_for_isa<'db, I>(
    db: &'db DriverDataBase,
    package: &RuntimePackage<'db>,
    isa: &I,
    declare_objects: bool,
    fixed_symbols: &[(RuntimeInstance<'db>, &str)],
    panics: NativePanics,
) -> Result<(Module, FxHashMap<RuntimeInstance<'db>, FuncRef>), LowerError>
where
    I: Isa,
    I::InstSet: LoweringInstSet,
{
    compile_package_with_adapters(
        db,
        package,
        isa,
        declare_objects,
        fixed_symbols,
        panics,
        &[],
    )
    .map(|(module, functions, _)| (module, functions))
}

/// An exported function whose parameters or result are not all scalars. The
/// function itself becomes private, under another symbol, and a public wrapper
/// with the scalar signature of the WebAssembly boundary takes its name.
pub(super) struct WasmAdapter<'db> {
    pub(super) instance: RuntimeInstance<'db>,
    /// The name the host calls.
    pub(super) name: String,
    pub(super) params: Vec<WasmParamShape>,
    pub(super) result: WasmResultShape,
}

pub(super) type WasmImportOverrides = BTreeMap<String, (String, String)>;
type LoweredModule<'db> = (
    Module,
    FxHashMap<RuntimeInstance<'db>, FuncRef>,
    WasmImportOverrides,
);

/// Lowers the package, and adds the wrapper of each adapter. `exports` are the
/// exports of the boundary's own signature, public under their names.
/// Also returns the per-symbol WebAssembly `(module, name)` import overrides.
#[cfg(feature = "wasm")]
pub(super) fn compile_wasm_package_sonatina<'db, I>(
    db: &'db DriverDataBase,
    package: &RuntimePackage<'db>,
    isa: &I,
    exports: &[(RuntimeInstance<'db>, &str)],
    adapters: &[WasmAdapter<'db>],
) -> Result<(Module, WasmImportOverrides), LowerError>
where
    I: Isa,
    I::InstSet: LoweringInstSet,
{
    let (module, functions, import_overrides) = compile_package_with_adapters(
        db,
        package,
        isa,
        false,
        exports,
        NativePanics::HostRevertOrTrap,
        adapters,
    )?;
    for (instance, _) in exports {
        let func = functions
            .get(instance)
            .copied()
            .ok_or_else(|| LowerError::Internal("wasm export was not lowered".into()))?;
        module.ctx.update_func_linkage(func, Linkage::Public);
    }
    Ok((module, import_overrides))
}

#[cfg(feature = "wasm")]
pub(super) fn compile_wasm_runtime_package_sonatina_for_isa<'db, I>(
    db: &'db DriverDataBase,
    package: &RuntimePackage<'db>,
    isa: &I,
    fixed_symbols: &[(RuntimeInstance<'db>, &str)],
    panics: NativePanics,
) -> Result<LoweredModule<'db>, LowerError>
where
    I: Isa,
    I::InstSet: LoweringInstSet,
{
    compile_package_with_adapters(db, package, isa, false, fixed_symbols, panics, &[])
}

fn compile_package_with_adapters<'db, I>(
    db: &'db DriverDataBase,
    package: &RuntimePackage<'db>,
    isa: &I,
    declare_objects: bool,
    fixed_symbols: &[(RuntimeInstance<'db>, &str)],
    panics: NativePanics,
    adapters: &[WasmAdapter<'db>],
) -> Result<LoweredModule<'db>, LowerError>
where
    I: Isa,
    I::InstSet: LoweringInstSet,
{
    let builder = ModuleBuilder::new(fe_module_ctx(isa));
    let mut lowerer = ModuleLowerer::new(
        db,
        builder,
        isa.inst_set(),
        package,
        fixed_symbols,
        adapters,
        panics,
        false,
    )?;
    lowerer.declare_functions()?;
    lowerer.lower_const_regions()?;
    lowerer.lower_bodies()?;
    lowerer.lower_wasm_adapters(adapters)?;
    if declare_objects {
        lowerer.declare_objects()?;
    }
    Ok(lowerer.finish())
}

struct ModuleLowerer<'db, 'a, I: 'static> {
    db: &'db DriverDataBase,
    builder: ModuleBuilder,
    inst_set: &'static I,
    package: &'a RuntimePackage<'db>,
    func_map: FxHashMap<mir::RuntimeInstance<'db>, FuncRef>,
    func_symbols: FxHashMap<mir::RuntimeInstance<'db>, String>,
    wasm_import_overrides: WasmImportOverrides,
    host_state_accessors: FxHashMap<mir::RuntimeInstance<'db>, HostState>,
    argument_packs: FxHashMap<mir::RuntimeInstance<'db>, Type>,
    section_membership: FxHashMap<mir::RuntimeInstance<'db>, Vec<mir::RuntimeSectionRef>>,
    type_cache: FxHashMap<LayoutId<'db>, Type>,
    layout_names: FxHashMap<LayoutId<'db>, String>,
    const_globals: FxHashMap<ConstRegionId<'db>, GlobalVariableRef>,
    const_names: FxHashMap<ConstRegionId<'db>, String>,
    external_code: FxHashMap<(String, mir::RuntimeSectionName), GlobalVariableRef>,
    /// The constant byte strings code copies, one global each.
    const_bytes: FxHashMap<Box<[u8]>, GlobalVariableRef>,
    /// Cached line-start offsets for panic source location formatting.
    file_line_starts: FxHashMap<common::file::File, Vec<u32>>,
    /// Exports that a wrapper stands in for: private, under their own symbol.
    adapted: FxHashSet<mir::RuntimeInstance<'db>>,
    panics: NativePanics,
    /// Whether each instruction records the runtime MIR statement it lowers
    /// (its frontend origin). Only trace views read them.
    origins: bool,
}

impl<'db, 'a, I: LoweringInstSet + 'static> ModuleLowerer<'db, 'a, I> {
    #[allow(clippy::too_many_arguments)]
    fn new(
        db: &'db DriverDataBase,
        builder: ModuleBuilder,
        inst_set: &'static I,
        package: &'a RuntimePackage<'db>,
        fixed_symbols: &[(RuntimeInstance<'db>, &str)],
        adapters: &[WasmAdapter<'db>],
        panics: NativePanics,
        origins: bool,
    ) -> Result<Self, LowerError> {
        // HIR and MIR lay memory out with the compilation target's `usize`,
        // so the backend's addresses must be as wide.
        let target = db.compilation_settings().target(db);
        let address_bits = usize::from(int_bits(builder.ctx.type_layout.pointer_repl()));
        if address_bits != target.usize_bits() {
            return Err(LowerError::Unsupported(format!(
                "the {target:?} compilation target has {}-bit addresses, but the {:?} backend has {address_bits}-bit addresses",
                target.usize_bits(),
                builder.ctx.triple.architecture,
            )));
        }
        #[cfg(feature = "wasm")]
        let wasm = builder.ctx.triple.architecture == Architecture::Wasm32;
        #[cfg(not(feature = "wasm"))]
        let wasm = false;
        // A wrapper takes the name of the export it adapts.
        let exported = || {
            fixed_symbols.iter().copied().chain(
                adapters
                    .iter()
                    .map(|adapter| (adapter.instance, adapter.name.as_str())),
            )
        };
        for (_, symbol) in exported() {
            if symbol.starts_with(COMPILER_SYMBOL_PREFIX) {
                return Err(LowerError::Unsupported(format!(
                    "exported symbol `{symbol}` is reserved: symbols starting with `{COMPILER_SYMBOL_PREFIX}` are the compiler's"
                )));
            }
            // An object's symbol is a function or data, not both.
            if symbol == HostState::Environ.global() {
                return Err(LowerError::Unsupported(format!(
                    "exported symbol `{symbol}` is reserved: native code reads the C library's `{symbol}` variable"
                )));
            }
            if wasm && WASM_RUNTIME_ROUTINES.contains(&symbol) {
                return Err(LowerError::Unsupported(format!(
                    "cannot export `{symbol}`: the name is reserved for a runtime routine"
                )));
            }
        }
        let (mut func_symbols, wasm_import_overrides) =
            assign_sonatina_function_symbols(db, package, fixed_symbols, adapters, wasm);
        // On WebAssembly, reject exporting any name that matches an `"env"`
        // host import, regardless of whether the import was written bare or
        // with `#[import(...)]`. Non-`"env"` namespaces coexist with exports.
        if wasm {
            let env_host_imports: FxHashSet<String> = package
                .functions(db)
                .iter()
                .copied()
                .filter(|function| function.linkage(db) == RuntimeLinkage::External)
                .filter_map(|function| {
                    let target = extern_import_target(db, function)?;
                    if is_wasm_builtin_runtime_routine(db, function, &target) {
                        return None;
                    }
                    let module = target.explicit_module.as_deref().unwrap_or("env");
                    (module == "env").then_some(target.effective_name)
                })
                .collect();
            for (_, symbol) in exported() {
                if env_host_imports.contains(symbol) {
                    return Err(LowerError::Unsupported(format!(
                        "cannot export `{symbol}`: the module imports an `extern` function of that name"
                    )));
                }
            }
        }
        // An adapted export moves to a symbol of its own, so that the wrapper
        // can take its name.
        for adapter in adapters {
            func_symbols.insert(adapter.instance, format!("{}$export", adapter.name));
        }
        Ok(Self {
            db,
            builder,
            inst_set,
            package,
            func_map: FxHashMap::default(),
            argument_packs: FxHashMap::default(),
            func_symbols,
            wasm_import_overrides,
            host_state_accessors: FxHashMap::default(),
            section_membership: compute_section_membership(db, package),
            type_cache: FxHashMap::default(),
            layout_names: FxHashMap::default(),
            const_globals: FxHashMap::default(),
            const_names: FxHashMap::default(),
            external_code: FxHashMap::default(),
            const_bytes: FxHashMap::default(),
            file_line_starts: FxHashMap::default(),
            adapted: adapters.iter().map(|adapter| adapter.instance).collect(),
            panics,
            origins,
        })
    }

    /// The public function of each adapter: it takes the parameters of the
    /// WebAssembly boundary, builds the arguments of the exported function, calls
    /// it and converts the result.
    fn lower_wasm_adapters(&mut self, adapters: &[WasmAdapter<'db>]) -> Result<(), LowerError> {
        for adapter in adapters {
            self.lower_wasm_adapter(adapter)?;
        }
        Ok(())
    }

    fn lower_wasm_adapter(&mut self, adapter: &WasmAdapter<'db>) -> Result<(), LowerError> {
        let body_ref = self.func_ref(adapter.instance)?;
        let (body_params, body_ret) = self.builder.ctx.func_sig(body_ref, |sig| {
            (sig.args().to_vec(), sig.ret_tys().first().copied())
        });
        let internal = |detail: &str| {
            LowerError::Internal(format!(
                "WebAssembly adapter of `{}`: {detail}",
                adapter.name
            ))
        };
        if adapter.params.len() != body_params.len() {
            return Err(internal("the parameters do not match the function"));
        }
        let mut params = Vec::new();
        for (shape, ty) in adapter.params.iter().zip(&body_params) {
            match shape {
                WasmParamShape::Scalar => params.push(*ty),
                WasmParamShape::Text => params.extend([Type::I32, Type::I32]),
            }
        }
        let ret = match adapter.result {
            WasmResultShape::Unit => None,
            WasmResultShape::Scalar => body_ret,
            WasmResultShape::Reply => Some(Type::I64),
        };
        let signature = match ret {
            Some(ret) => Signature::new_single(&adapter.name, Linkage::Public, &params, ret),
            None => Signature::new_unit(&adapter.name, Linkage::Public, &params),
        };
        let wrapper = self
            .builder
            .declare_function(signature)
            .map_err(|err| LowerError::Internal(format!("failed to declare function: {err}")))?;

        let object_pointee = |ty: Type| match ty.resolve_compound(&self.builder.ctx) {
            Some(CompoundType::ObjRef(inner)) => Some(inner),
            _ => None,
        };
        let text_types = body_params
            .iter()
            .map(|ty| (object_pointee(*ty), *ty))
            .collect::<Vec<_>>();
        let ret_pointee = body_ret.and_then(object_pointee);
        let is = self.inst_set;
        let mut fb = self.builder.func_builder::<InstInserter>(wrapper);
        let block = fb.append_block();
        fb.switch_to_block(block);
        let incoming = fb.func.arg_values.to_vec();
        let mut incoming = incoming.into_iter();
        let mut args = SmallVec::new();
        for (shape, (pointee, ty)) in adapter.params.iter().zip(text_types) {
            let mut next = || incoming.next().ok_or_else(|| internal("missing parameter"));
            match shape {
                WasmParamShape::Scalar => args.push(next()?),
                WasmParamShape::Text => {
                    // A `HostText` is a struct of the address and the length, held
                    // in an object when the function takes it by reference.
                    let value_ty = pointee.unwrap_or(ty);
                    let parts = smallvec![next()?, next()?];
                    let text = fb.insert_inst(AggMake::new(is, value_ty, parts), value_ty);
                    if pointee.is_some() {
                        let object = fb.insert_inst(ObjAlloc::new(is, value_ty), ty);
                        fb.insert_inst_no_result(ObjStore::new(is, object, text));
                        args.push(object);
                    } else {
                        args.push(text);
                    }
                }
            }
        }
        match (body_ret, adapter.result) {
            (None, _) => {
                fb.insert_inst_no_result(Call::new(is, body_ref, args));
                fb.insert_inst_no_result(Return::new_unit(is));
            }
            (Some(ret_ty), WasmResultShape::Reply) => {
                let mut reply = fb.insert_inst(Call::new(is, body_ref, args), ret_ty);
                if let Some(inner) = ret_pointee {
                    reply = fb.insert_inst(ObjLoad::new(is, reply), inner);
                }
                // The reply is a struct of the tag and the payload, both `u32`.
                let mut words = Vec::new();
                for field in 0..2u64 {
                    let index = fb.make_imm_value(I256::from(field));
                    let word = fb.insert_inst(ExtractValue::new(is, reply, index), Type::I32);
                    words.push(fb.insert_inst(Zext::new(is, word, Type::I64), Type::I64));
                }
                let shift = fb.make_imm_value(Immediate::I64(32));
                let high = fb.insert_inst(Shl::new(is, shift, words[1]), Type::I64);
                let packed = fb.insert_inst(Or::new(is, words[0], high), Type::I64);
                fb.insert_inst_no_result(Return::new_single(is, packed));
            }
            (Some(ret_ty), _) => {
                let value = fb.insert_inst(Call::new(is, body_ref, args), ret_ty);
                fb.insert_inst_no_result(Return::new_single(is, value));
            }
        }
        fb.seal_all();
        fb.finish();
        Ok(())
    }

    fn finish(self) -> LoweredModule<'db> {
        (
            self.builder.build(),
            self.func_map,
            self.wasm_import_overrides,
        )
    }

    fn inst_set(&self) -> &'static I {
        self.inst_set
    }

    fn required_inst<T: InstExt>(&self) -> Result<&'static dyn HasInst<T>, LowerError> {
        T::belongs_to(self.inst_set).ok_or_else(|| {
            let path = std::any::type_name::<T>();
            let name = path.rsplit("::").next().unwrap_or(path);
            let note = if path.contains("::evm::") {
                " (an EVM-only instruction)"
            } else {
                ""
            };
            LowerError::Unsupported(format!(
                "target `{}` does not support instruction `{name}`{note}",
                self.builder.ctx.triple,
            ))
        })
    }

    fn is_native_target(&self) -> bool {
        is_native_architecture(self.builder.ctx.triple.architecture)
    }

    /// Whether a panic or a revert ends the module in a bare trap, which
    /// ignores their operands.
    fn traps_on_panic(&self) -> bool {
        self.is_native_target() && self.panics == NativePanics::Trap
    }

    fn is_wasm_target(&self) -> bool {
        #[cfg(feature = "wasm")]
        {
            self.builder.ctx.triple.architecture == Architecture::Wasm32
        }
        #[cfg(not(feature = "wasm"))]
        {
            false
        }
    }

    /// An address in `space`: a byte pointer for native memory, and otherwise
    /// its integer.
    fn address_ty(&self, space: AddressSpace) -> Type {
        if space == AddressSpace::Memory && self.is_native_target() {
            self.builder.ptr_type(Type::I8)
        } else {
            self.address_int_ty(space)
        }
    }

    /// An address in `space` as an integer: the backend's pointer integer for
    /// memory, as wide as the compilation target's `usize`, and a word for the
    /// EVM's word-addressed spaces.
    fn address_int_ty(&self, space: AddressSpace) -> Type {
        if space == AddressSpace::Memory {
            self.builder.ctx.type_layout.pointer_repl()
        } else {
            Type::I256
        }
    }

    fn function_symbol(&self, instance: RuntimeInstance<'db>) -> String {
        self.func_symbols
            .get(&instance)
            .cloned()
            .or_else(|| {
                self.package
                    .functions(self.db)
                    .iter()
                    .copied()
                    .find(|function| function.instance(self.db) == instance)
                    .map(|function| function.symbol(self.db).clone())
            })
            .unwrap_or_else(|| format!("{:?}", instance.key(self.db)))
    }

    fn sections_for_function(&self, instance: RuntimeInstance<'db>) -> &[mir::RuntimeSectionRef] {
        self.section_membership
            .get(&instance)
            .map(Vec::as_slice)
            .unwrap_or(&[])
    }

    fn format_symbol_for_diagnostic(&self, symbol: &str) -> String {
        if let Some((module, name)) = self.wasm_import_overrides.get(symbol) {
            format!("({module:?}, {name:?})")
        } else {
            format!("`{symbol}`")
        }
    }

    fn declare_functions(&mut self) -> Result<(), LowerError> {
        let db = self.db;
        // A symbol has one function, so an `extern` declaration of an exported
        // function calls it, and every other `extern` declaration of a symbol
        // shares its first one's import. Definitions come first, to give the
        // function its linkage.
        let (imports, definitions): (Vec<_>, Vec<_>) = self
            .package
            .functions(db)
            .iter()
            .copied()
            .partition(|function| function.linkage(db) == RuntimeLinkage::External);
        let mut declared = FxHashMap::default();
        for function in definitions.into_iter().chain(imports) {
            let signature = self.lower_signature(function)?;
            let symbol = signature.name().to_string();
            let external = function.linkage(db) == RuntimeLinkage::External;
            let func_ref =
                self.builder.declare_function(signature).map_err(|err| {
                    match declared.get(&symbol).filter(|_| external) {
                        Some(&(first, first_external)) => LowerError::Unsupported(format!(
                            "conflicting {}declarations of {}: {} and {}",
                            if first_external { "`extern` " } else { "" },
                            self.format_symbol_for_diagnostic(&symbol),
                            describe_extern(db, first),
                            describe_extern(db, function),
                        )),
                        None => LowerError::Internal(format!("failed to declare function: {err}")),
                    }
                })?;
            declared.entry(symbol).or_insert((function, external));
            self.apply_func_hints(func_ref, function);
            self.func_map.insert(function.instance(self.db), func_ref);
        }
        Ok(())
    }

    fn lower_signature(&mut self, function: RuntimeFunction<'db>) -> Result<Signature, LowerError> {
        let instance = function.instance(self.db);
        let (mut args, ret) = self.signature_tys(instance)?;
        let symbol = self.function_symbol(instance);
        let import_target = (function.linkage(self.db) == RuntimeLinkage::External)
            .then(|| extern_import_target(self.db, function))
            .flatten();
        if !self.is_wasm_target()
            && let Some(target) = &import_target
            && let Some(module) = &target.explicit_module
        {
            return Err(LowerError::Unsupported(format!(
                "extern function {} specifies `#[import(module = {module:?})]`, which is only supported on WebAssembly",
                describe_extern(self.db, function),
            )));
        }
        let effective_module = import_target
            .as_ref()
            .and_then(|target| target.explicit_module.as_deref())
            .unwrap_or("env");
        let effective_name = import_target
            .as_ref()
            .map_or(symbol.as_str(), |target| target.effective_name.as_str());
        let is_bare_import = import_target.as_ref().is_none_or(|target| target.is_bare);
        // The compiler defines the host state accessors that `std::env` and
        // `std::process` declare privately up front. Only bare declarations
        // matching the expected Fe signature (checked before native pointer
        // lowering erases pointer depth) are recognized; aliases via
        // `#[import(name = "...")]` or wrong signatures are rejected as
        // reserved `__fe_` symbols.
        let host_state = (function.linkage(self.db) == RuntimeLinkage::External
            && self.is_native_target()
            && !self.is_wasm_target()
            && is_bare_import)
            .then(|| HostState::from_accessor(effective_name))
            .flatten()
            .filter(|state| {
                semantic_func(self.db, function)
                    .is_some_and(|func| state.matches_fe_signature(self.db, func))
            });
        if let Some(state) = host_state {
            self.host_state_accessors.insert(instance, state);
        }
        let check_reserved = !self.is_wasm_target() || effective_module == "env";
        if function.linkage(self.db) == RuntimeLinkage::External
            && check_reserved
            && effective_name.starts_with(COMPILER_SYMBOL_PREFIX)
            && host_state.is_none()
            && semantic_func(self.db, function).is_none_or(|func| {
                func.top_mod(self.db).ingot(self.db).kind(self.db) != IngotKind::Core
            })
        {
            return Err(LowerError::Unsupported(format!(
                "extern symbol `{effective_name}` is reserved: symbols starting with `{COMPILER_SYMBOL_PREFIX}` are the compiler's"
            )));
        }
        if function.linkage(self.db) == RuntimeLinkage::External {
            let is_wasm_runtime_routine = import_target
                .as_ref()
                .is_some_and(|target| is_wasm_builtin_runtime_routine(self.db, function, target));
            if self.is_wasm_target() && !is_wasm_runtime_routine {
                // The host sees `bool` and narrow integers as an `i32` holding
                // the zero-extended value. The package builder has already
                // named any other type.
                // Only the compiler's own `"env"` imports also pass addresses, as an `i32`.
                let is_compiler_env_import = effective_module == "env"
                    && effective_name.starts_with(COMPILER_SYMBOL_PREFIX)
                    && semantic_func(self.db, function).is_none_or(|func| {
                        func.top_mod(self.db).ingot(self.db).kind(self.db) == IngotKind::Core
                    });
                let address =
                    |ty: &Type| is_compiler_env_import && ty.is_pointer(&self.builder.ctx);
                if args.iter().chain(ret.iter()).any(|ty| {
                    !matches!(ty, Type::I1 | Type::I8 | Type::I16 | Type::I32 | Type::I64)
                        && !address(ty)
                }) {
                    return Err(LowerError::Unsupported(format!(
                        "extern function {} requires bool and integer ABI values of at most 64 bits on WebAssembly",
                        self.format_symbol_for_diagnostic(&symbol),
                    )));
                }
            } else if !self.is_native_target()
                || args
                    .iter()
                    .chain(ret.iter())
                    .any(|ty| !is_c_abi_value(ty, &self.builder.ctx))
            {
                return Err(LowerError::Unsupported(format!(
                    "extern function `{effective_name}` requires a native target and i32/i64 or raw-pointer ABI values"
                )));
            }
        }
        // Sonatina may add an out pointer for a compound return value. Reserve
        // that slot before its aggregate ABI legalization runs.
        let return_slots = usize::from(matches!(ret, Some(Type::Compound(_))));
        if !self.is_native_target() && args.len() + return_slots > MAX_DIRECT_CALL_ARGS {
            // Keep the fields typed, including object references and aggregates.
            // A fresh object at each call also keeps recursive calls independent.
            let pack = self
                .builder
                .declare_struct_type(&format!("{symbol}__args"), &args, false);
            self.argument_packs.insert(instance, pack);
            args = vec![self.builder.objref_type(pack)];
        }
        let linkage = if host_state.is_some() || self.adapted.contains(&instance) {
            Linkage::Private
        } else {
            linkage_for_runtime(function.linkage(self.db))
        };
        let mut signature = match ret {
            Some(ret) => Signature::new_single(&symbol, linkage, &args, ret),
            None => Signature::new_unit(&symbol, linkage, &args),
        };
        signature.set_variadic(instance.key(self.db).is_variadic(self.db));
        // No access outlives the call it is passed to: Fe stores, returns
        // and captures none. Nothing writes through a read-only access.
        let accesses = if self.argument_packs.contains_key(&instance) {
            Vec::new()
        } else {
            runtime_param_accesses(self.db, instance.key(self.db))
        };
        for (idx, ty) in args.iter().enumerate() {
            if ty.is_obj_ref(&self.builder.ctx) {
                signature.set_nocapture_arg(idx);
                if accesses.get(idx) == Some(&Some(BorrowAccess::ReadOnly)) {
                    signature.set_readonly_arg(idx);
                }
            }
        }
        Ok(signature)
    }

    /// Every runtime function of a symbol shares its Sonatina function,
    /// which is cold if any of them is.
    fn apply_func_hints(&self, func_ref: FuncRef, function: RuntimeFunction<'db>) {
        let hint = match function.inline_hint(self.db) {
            RuntimeInlineHint::Auto => sonatina_ir::InlineHint::Auto,
            RuntimeInlineHint::Hint => sonatina_ir::InlineHint::Inline,
            RuntimeInlineHint::Always => sonatina_ir::InlineHint::Always,
            RuntimeInlineHint::Never => sonatina_ir::InlineHint::Never,
        };
        self.builder.ctx.set_inline_hint(func_ref, hint);
        if function.cold(self.db) {
            self.builder.ctx.set_func_hints(func_ref, FuncHints::COLD);
        }
    }

    fn lower_const_regions(&mut self) -> Result<(), LowerError> {
        for &region in self.package.const_regions(self.db) {
            self.lower_const_region(region)?;
        }
        Ok(())
    }

    fn lower_const_region(
        &mut self,
        region: ConstRegionId<'db>,
    ) -> Result<GlobalVariableRef, LowerError> {
        if let Some(&existing) = self.const_globals.get(&region) {
            return Ok(existing);
        }

        let layout = region.layout(self.db);
        let ty = self.ty_for_layout(layout)?;
        let init = self.gv_initializer_for_const(
            region.value(self.db).clone(),
            &RuntimeClass::AggregateValue { layout },
        )?;
        let name = self.const_name(region);
        let gv = self.builder.declare_gv(GlobalVariableData::constant(
            name,
            ty,
            Linkage::Private,
            init,
        ));
        self.const_globals.insert(region, gv);
        Ok(gv)
    }

    fn gv_initializer_for_const(
        &mut self,
        node: ConstNode<'db>,
        expected: &RuntimeClass<'db>,
    ) -> Result<sonatina_ir::global_variable::GvInitializer, LowerError> {
        Ok(match (node, expected) {
            (ConstNode::Scalar(scalar), RuntimeClass::Scalar(_)) => {
                sonatina_ir::global_variable::GvInitializer::make_imm(
                    self.immediate_for_const(&scalar, Some(expected))?,
                )
            }
            (ConstNode::Aggregate { layout, fields }, expected) => {
                let RuntimeClass::AggregateValue {
                    layout: expected_layout,
                } = expected
                else {
                    return Err(LowerError::Internal(format!(
                        "const aggregate `{layout:?}` has non-aggregate runtime class `{expected:?}`"
                    )));
                };
                if layout != *expected_layout {
                    return Err(LowerError::Internal(format!(
                        "const aggregate layout `{layout:?}` does not match expected layout \
                         `{expected_layout:?}`"
                    )));
                }
                match layout.data(self.db) {
                    Layout::Array(data) => {
                        if fields.len() != data.len as usize {
                            return Err(LowerError::Internal(format!(
                                "const array `{layout:?}` has {} fields but its layout requires {}",
                                fields.len(),
                                data.len
                            )));
                        }
                        sonatina_ir::global_variable::GvInitializer::make_array(
                            fields
                                .into_vec()
                                .into_iter()
                                .map(|field| self.gv_initializer_for_const(field, &data.elem))
                                .collect::<Result<Vec<_>, _>>()?,
                        )
                    }
                    Layout::Struct(data) => {
                        if fields.len() != data.fields.len() {
                            return Err(LowerError::Internal(format!(
                                "const struct `{layout:?}` has {} fields but its layout requires {}",
                                fields.len(),
                                data.fields.len()
                            )));
                        }
                        sonatina_ir::global_variable::GvInitializer::make_struct(
                            fields
                                .into_vec()
                                .into_iter()
                                .zip(data.fields)
                                .map(|(field, class)| self.gv_initializer_for_const(field, &class))
                                .collect::<Result<Vec<_>, _>>()?,
                        )
                    }
                    Layout::Enum(_) => {
                        return Err(LowerError::Unsupported(
                            "enum const globals are not yet supported by Sonatina object data encoding"
                                .to_string(),
                        ));
                    }
                }
            }
            (ConstNode::Scalar(scalar), expected) => {
                return Err(LowerError::Internal(format!(
                    "const scalar `{scalar:?}` has non-scalar runtime class `{expected:?}`"
                )));
            }
        })
    }

    fn declare_external_code(
        &mut self,
        external_code: &[((String, mir::RuntimeSectionName), Vec<u8>)],
    ) {
        for (idx, (key, bytes)) in external_code.iter().enumerate() {
            let gv = self.declare_bytes_global(format!("external_code_{idx}"), bytes);
            self.external_code.insert(key.clone(), gv);
        }
    }

    /// The private constant global holding `bytes`, shared by every copy of
    /// the same bytes.
    fn const_bytes_global(&mut self, bytes: &[u8]) -> GlobalVariableRef {
        if let Some(&gv) = self.const_bytes.get(bytes) {
            return gv;
        }
        let gv =
            self.declare_bytes_global(format!("const_bytes_{}", self.const_bytes.len()), bytes);
        self.const_bytes.insert(bytes.into(), gv);
        gv
    }

    fn line_col_for_byte(&mut self, file: common::file::File, byte: u32) -> (u32, u32) {
        let text = file.text(self.db);
        let starts = self.file_line_starts.entry(file).or_insert_with(|| {
            std::iter::once(0)
                .chain(
                    text.char_indices()
                        .filter(|(_, ch)| *ch == '\n')
                        .map(|(idx, _)| idx as u32 + 1),
                )
                .collect()
        });
        let line_index = starts
            .partition_point(|start| *start <= byte)
            .saturating_sub(1);
        let line_start = starts.get(line_index).copied().unwrap_or(0);
        let column = text
            .get(line_start as usize..byte as usize)
            .map_or(0, |prefix| prefix.chars().count()) as u32
            + 1;
        (line_index as u32 + 1, column)
    }

    fn panic_file_display(&self, file: common::file::File) -> String {
        let rel = file.path(self.db);
        if let Some(ingot) = file.containing_ingot(self.db) {
            match ingot.kind(self.db) {
                IngotKind::Core => {
                    return rel
                        .as_ref()
                        .map_or_else(|| "core".to_string(), |rel| format!("core/{rel}"));
                }
                IngotKind::Std => {
                    return rel
                        .as_ref()
                        .map_or_else(|| "std".to_string(), |rel| format!("std/{rel}"));
                }
                IngotKind::StandAlone | IngotKind::Local | IngotKind::External => {
                    if ingot.standalone_file(self.db).is_some() {
                        if let Some(rel) = rel {
                            return rel.to_string();
                        }
                    } else if let Some(rel) = rel {
                        if let Some(name) = ingot
                            .config(self.db)
                            .as_ref()
                            .and_then(|config| config.metadata.name.as_ref())
                        {
                            return format!("{name}/{rel}");
                        }
                        return rel.to_string();
                    }
                }
            }
        }
        if let Some(rel) = rel {
            return rel.to_string();
        }
        file.url(self.db)
            .map(|url| {
                url.path_segments()
                    .and_then(|mut s| s.next_back())
                    .filter(|s| !s.is_empty())
                    .map(ToString::to_string)
                    .unwrap_or_else(|| url.to_string())
            })
            .unwrap_or_else(|| "<unknown>".to_string())
    }

    fn declare_bytes_global(&mut self, name: String, bytes: &[u8]) -> GlobalVariableRef {
        let ty = self.builder.declare_array_type(Type::I8, bytes.len());
        let init = sonatina_ir::global_variable::GvInitializer::make_array(
            bytes
                .iter()
                .map(|byte| {
                    sonatina_ir::global_variable::GvInitializer::make_imm(Immediate::I8(
                        *byte as i8,
                    ))
                })
                .collect(),
        );
        self.builder.declare_gv(GlobalVariableData::constant(
            name,
            ty,
            Linkage::Private,
            init,
        ))
    }

    fn external_code_symbol(&self, region: mir::RuntimeCodeRegion<'db>) -> Option<SymbolRef> {
        let resolved = self
            .package
            .code_regions(self.db)
            .iter()
            .copied()
            .find(|resolved| resolved.region(self.db) == region)?;
        let source = resolved.source(self.db);
        self.external_code
            .get(&(source.object().to_string(), source.section().clone()))
            .map(|gv| SymbolRef::Global(*gv))
    }

    fn lower_bodies(&mut self) -> Result<(), LowerError> {
        for &function in self.package.functions(self.db) {
            if function.linkage(self.db) == RuntimeLinkage::External {
                let instance = function.instance(self.db);
                if let Some(&state) = self.host_state_accessors.get(&instance) {
                    let func = self.func_ref(instance)?;
                    self.define_host_state_accessor(func, state)?;
                }
                continue;
            }
            let instance = function.instance(self.db);
            let body = instance.body(self.db).clone();
            let func_ref = self.func_ref(instance)?;
            let ctx = FunctionLowerer::new(self, body, func_ref)?;
            ctx.lower()?;
        }
        Ok(())
    }

    fn declare_objects(&mut self) -> Result<(), LowerError> {
        for &object in self.package.objects(self.db) {
            let mut object_builder = ObjectBuilder::new(object.name(self.db).clone());
            for section in object.sections(self.db) {
                let section_builder =
                    object_builder.section(super::section_name_for_runtime(&section.name));
                section_builder.entry(self.func_ref(section.entry.instance(self.db))?);
                for embed in &section.embeds {
                    match &embed.source {
                        mir::RuntimeSectionRef::Local { object: _, section } => {
                            section_builder.embed_local(
                                super::section_name_for_runtime(section),
                                EmbedSymbol::from(embed.as_symbol.clone()),
                            );
                        }
                        mir::RuntimeSectionRef::External { object, section }
                            if self
                                .external_code
                                .contains_key(&(object.clone(), section.clone())) => {}
                        mir::RuntimeSectionRef::External { object, section } => {
                            section_builder.embed_external(
                                object.clone(),
                                super::section_name_for_runtime(section),
                                EmbedSymbol::from(embed.as_symbol.clone()),
                            );
                        }
                    }
                }
            }
            object_builder
                .declare(&mut self.builder)
                .map_err(|err| LowerError::Internal(format!("failed to declare object: {err}")))?;
        }
        Ok(())
    }

    fn func_ref(&self, instance: mir::RuntimeInstance<'db>) -> Result<FuncRef, LowerError> {
        self.func_map.get(&instance).copied().ok_or_else(|| {
            let declared = self
                .package
                .functions(self.db)
                .iter()
                .map(|func| describe_runtime_instance(self.db, func.instance(self.db)))
                .collect::<Vec<_>>();
            LowerError::Internal(format!(
                "missing declared function for {instance:?}: {}; declared={declared:?}",
                describe_runtime_instance(self.db, instance),
            ))
        })
    }

    fn ty_for_layout(&mut self, layout: LayoutId<'db>) -> Result<Type, LowerError> {
        if let Some(&existing) = self.type_cache.get(&layout) {
            return Ok(existing);
        }

        let ty = match layout.data(self.db) {
            Layout::Struct(data) => {
                let fields = data
                    .fields
                    .iter()
                    .map(|field| self.ty_for_class(field))
                    .collect::<Result<Vec<_>, _>>()?;
                let name = self.layout_name(layout);
                self.builder.declare_struct_type(&name, &fields, false)
            }
            Layout::Array(data) => {
                let elem = self.ty_for_class(&data.elem)?;
                self.builder.declare_array_type(elem, data.len as usize)
            }
            Layout::Enum(data) => {
                if data.variants.is_empty() {
                    return Err(LowerError::Internal(
                        "cannot lower empty enum layout to Sonatina".to_string(),
                    ));
                }
                let variants = data
                    .variants
                    .iter()
                    .enumerate()
                    .map(|(idx, variant)| {
                        Ok(VariantData {
                            name: format!("variant_{idx}"),
                            explicit_discriminant: None,
                            fields: variant
                                .fields
                                .iter()
                                .map(|field| self.ty_for_class(field))
                                .collect::<Result<Vec<_>, LowerError>>()?,
                        })
                    })
                    .collect::<Result<Vec<_>, LowerError>>()?;
                let name = self.layout_name(layout);
                self.builder
                    .declare_enum_type(&name, &variants, EnumReprHint::Default)
            }
        };
        self.type_cache.insert(layout, ty);
        Ok(ty)
    }

    fn const_name(&mut self, region: ConstRegionId<'db>) -> String {
        if let Some(name) = self.const_names.get(&region) {
            return name.clone();
        }
        let name = format!("const_region_{}", self.const_names.len());
        self.const_names.insert(region, name.clone());
        name
    }

    fn layout_name(&mut self, layout: LayoutId<'db>) -> String {
        if let Some(name) = self.layout_names.get(&layout) {
            return name.clone();
        }
        let name = format!("layout_{}", self.layout_names.len());
        self.layout_names.insert(layout, name.clone());
        name
    }

    /// The parameter and return types of `instance`.
    fn signature_tys(
        &mut self,
        instance: RuntimeInstance<'db>,
    ) -> Result<(Vec<Type>, Option<Type>), LowerError> {
        let signature = instance.interface_signature(self.db);
        let params = signature
            .params
            .iter()
            .map(|param| self.ty_for_class(&param.class))
            .collect::<Result<_, _>>()?;
        let ret = signature
            .ret
            .as_ref()
            .map(|class| self.ty_for_class(class))
            .transpose()?;
        Ok((params, ret))
    }

    fn ty_for_class(&mut self, class: &RuntimeClass<'db>) -> Result<Type, LowerError> {
        Ok(match class {
            RuntimeClass::Scalar(scalar) => self.scalar_ty(scalar)?,
            RuntimeClass::AggregateValue { layout } => self.ty_for_layout(*layout)?,
            RuntimeClass::Ref { pointee, kind, .. } => match kind {
                RefKind::Const => {
                    let pointee_ty = self.ty_for_class(pointee)?;
                    self.builder.constref_type(pointee_ty)
                }
                RefKind::Object => {
                    let pointee_ty = self.ty_for_class(pointee)?;
                    self.builder.objref_type(pointee_ty)
                }
                RefKind::Provider {
                    space: AddressSpace::Memory,
                    ..
                } => {
                    let pointee_ty = self.ty_for_class(pointee)?;
                    self.builder.objref_type(pointee_ty)
                }
                RefKind::Native => self.address_ty(AddressSpace::Memory),
                RefKind::Provider { space, .. } => self.address_ty(*space),
            },
            RuntimeClass::RawAddr { space, .. } => self.address_ty(*space),
        })
    }

    fn scalar_ty(&mut self, scalar: &ScalarClass<'db>) -> Result<Type, LowerError> {
        Ok(match scalar.role {
            mir::ScalarRole::EnumTag { enum_layout } => self.enum_tag_ty(enum_layout)?,
            _ => self.scalar_repr_ty(scalar),
        })
    }

    /// The type of `scalar`'s representation, which for an enum tag is its
    /// integer. A memory address is a pointer on native targets.
    fn scalar_repr_ty(&self, scalar: &ScalarClass<'db>) -> Type {
        match scalar.role {
            mir::ScalarRole::Pointer => self.address_ty(AddressSpace::Memory),
            _ => scalar_ty(scalar),
        }
    }

    fn enum_tag_ty(&mut self, enum_layout: LayoutId<'db>) -> Result<Type, LowerError> {
        let Type::Compound(enum_ty) = self.ty_for_layout(enum_layout)? else {
            return Err(LowerError::Internal(format!(
                "enum layout `{enum_layout:?}` should lower to a compound type"
            )));
        };
        Ok(Type::EnumTag(enum_ty))
    }

    fn immediate_for_const(
        &mut self,
        scalar: &ConstScalar,
        class: Option<&RuntimeClass<'db>>,
    ) -> Result<Immediate, LowerError> {
        if let Some(RuntimeClass::Scalar(ScalarClass {
            role: mir::ScalarRole::EnumTag { enum_layout },
            ..
        })) = class
        {
            let ConstScalar::Int { words, .. } = scalar else {
                return Err(LowerError::Internal(format!(
                    "enum tag constant should be integer-backed, found `{scalar:?}`"
                )));
            };
            let Type::EnumTag(enum_ty) = self.enum_tag_ty(*enum_layout)? else {
                unreachable!("enum tag layouts should lower to enum tag types");
            };
            return Ok(Immediate::EnumTag {
                enum_ty,
                value: bytes_to_i256(words, false),
            });
        }
        if let Some(RuntimeClass::Scalar(class)) = class {
            if !scalar.fits_repr(class.repr) {
                return Err(LowerError::Internal(format!(
                    "const scalar `{scalar:?}` does not fit runtime class `{class:?}`"
                )));
            }
            // A pointer constant is its address integer.
            let ty = scalar_ty(class);
            return Ok(match scalar {
                ConstScalar::Bool(value) => Immediate::from(*value),
                ConstScalar::Int { signed, words, .. } => {
                    Immediate::from_i256(bytes_to_i256(words, *signed), ty)
                }
                ConstScalar::FixedBytes(bytes) => {
                    Immediate::from_i256(bytes_to_i256(bytes, false), ty)
                }
                ConstScalar::Address { bytes, .. } => {
                    Immediate::from_i256(bytes_to_i256(bytes, false), ty)
                }
            });
        }
        Ok(match scalar {
            ConstScalar::Bool(value) => Immediate::from(*value),
            ConstScalar::Int {
                bits,
                signed,
                words,
            } => Immediate::from_i256(bytes_to_i256(words, *signed), int_ty(*bits)),
            ConstScalar::FixedBytes(bytes) => {
                // The value may hold fewer bytes than the declared class
                // (e.g. a short string literal for a `String<N>` slot), so
                // type the immediate from the class when we have one.
                let ty = match class {
                    Some(RuntimeClass::Scalar(ScalarClass {
                        repr: mir::ScalarRepr::FixedBytes { len },
                        ..
                    })) => fixed_bytes_ty(*len),
                    _ => fixed_bytes_ty(bytes.len() as u16),
                };
                Immediate::from_i256(bytes_to_i256(bytes, false), ty)
            }
            ConstScalar::Address { bytes, .. } => {
                Immediate::from_i256(bytes_to_i256(bytes, false), Type::I256)
            }
        })
    }

    fn enum_tag_immediate(
        &mut self,
        enum_layout: LayoutId<'db>,
        value: u16,
    ) -> Result<Immediate, LowerError> {
        let Type::EnumTag(enum_ty) = self.enum_tag_ty(enum_layout)? else {
            unreachable!("enum tag layouts should lower to enum tag types");
        };
        Ok(Immediate::EnumTag {
            enum_ty,
            value: I256::from(value as u64),
        })
    }
}

struct ExternImportTarget {
    explicit_module: Option<String>,
    effective_name: String,
    is_bare: bool,
}

fn extern_import_target<'db>(
    db: &'db DriverDataBase,
    function: RuntimeFunction<'db>,
) -> Option<ExternImportTarget> {
    let func = semantic_func(db, function)?;
    if !func.is_extern(db) {
        return None;
    }
    let fe_name = func.name(db).to_opt()?.data(db).to_string();
    let imp = func.extern_import(db);
    let explicit_module = imp.and_then(|i| i.module).map(|s| s.data(db).to_string());
    let explicit_name = imp.and_then(|i| i.name).map(|s| s.data(db).to_string());
    let is_bare = explicit_module.is_none() && explicit_name.is_none();
    let effective_name = explicit_name.unwrap_or(fe_name);
    Some(ExternImportTarget {
        explicit_module,
        effective_name,
        is_bare,
    })
}

fn is_wasm_builtin_runtime_routine<'db>(
    db: &'db DriverDataBase,
    function: RuntimeFunction<'db>,
    target: &ExternImportTarget,
) -> bool {
    target.is_bare
        && WASM_RUNTIME_ROUTINES.contains(&target.effective_name.as_str())
        && semantic_func(db, function)
            .is_some_and(|func| func.top_mod(db).ingot(db).kind(db) == IngotKind::Core)
}

fn assign_sonatina_function_symbols<'db>(
    db: &'db DriverDataBase,
    package: &RuntimePackage<'db>,
    fixed_symbols: &[(RuntimeInstance<'db>, &str)],
    adapters: &[WasmAdapter<'db>],
    wasm: bool,
) -> (
    FxHashMap<mir::RuntimeInstance<'db>, String>,
    WasmImportOverrides,
) {
    let functions = package.functions(db);
    let mut wasm_import_overrides = BTreeMap::new();
    let mut wasm_import_symbols: FxHashMap<RuntimeInstance<'db>, String> = FxHashMap::default();

    if wasm {
        // Reserve built-in runtime routine names, exported names, adapter
        // names, and any bare `"env"` import names before picking synthetic
        // IR symbols for explicit `#[import(...)]` declarations.
        let mut reserved: FxHashSet<String> = WASM_RUNTIME_ROUTINES
            .iter()
            .map(|name| (*name).to_string())
            .collect();
        for (_, sym) in fixed_symbols {
            reserved.insert((*sym).to_string());
        }
        for adapter in adapters {
            reserved.insert(adapter.name.clone());
            reserved.insert(format!("{}$export", adapter.name));
        }

        // Group Wasm host imports by resolved `(module, name)`.
        let mut groups: BTreeMap<(String, String), (bool, Vec<RuntimeInstance<'db>>)> =
            BTreeMap::new();
        for &function in functions {
            if function.linkage(db) != RuntimeLinkage::External {
                continue;
            }
            let Some(target) = extern_import_target(db, function) else {
                continue;
            };
            if is_wasm_builtin_runtime_routine(db, function, &target) {
                continue;
            }
            let module = target.explicit_module.unwrap_or_else(|| "env".to_string());
            let key = (module, target.effective_name);
            let entry = groups.entry(key).or_insert((false, Vec::new()));
            entry.0 |= target.is_bare;
            entry.1.push(function.instance(db));
        }

        for ((module, name), (any_bare, _)) in &groups {
            if module == "env" && *any_bare && !WASM_RUNTIME_ROUTINES.contains(&name.as_str()) {
                reserved.insert(name.clone());
            }
        }

        for ((module, name), (any_bare, instances)) in groups {
            let symbol =
                if module == "env" && any_bare && !WASM_RUNTIME_ROUTINES.contains(&name.as_str()) {
                    name
                } else {
                    let base = format!(
                        "wasm_import__{}__{}",
                        sanitize_ident_segment(&module),
                        sanitize_ident_segment(&name)
                    );
                    let mut candidate = base.clone();
                    let mut suffix = 1u32;
                    while reserved.contains(&candidate) {
                        candidate = format!("{base}_{suffix}");
                        suffix += 1;
                    }
                    reserved.insert(candidate.clone());
                    wasm_import_overrides.insert(candidate.clone(), (module, name));
                    candidate
                };
            for instance in instances {
                wasm_import_symbols.insert(instance, symbol.clone());
            }
        }
    }

    let inputs = functions
        .iter()
        .map(|function| FunctionSymbolInput {
            owner: function.owner(db).clone(),
            fixed_symbol: fixed_symbols
                .iter()
                .find(|(instance, _)| *instance == function.instance(db))
                .map(|(_, symbol)| symbol.to_string())
                .or_else(|| wasm_import_symbols.get(&function.instance(db)).cloned())
                .or_else(|| {
                    let semantic = function.instance(db).key(db).semantic(db)?;
                    let BodyOwner::Func(func, _) = semantic.key(db).owner(db) else {
                        return None;
                    };
                    if func.is_extern(db) {
                        return extern_import_target(db, *function).map(|t| t.effective_name);
                    }
                    (function.linkage(db) == RuntimeLinkage::Internal).then(|| {
                        func.name(db)
                            .to_opt()
                            .expect("function name")
                            .data(db)
                            .to_string()
                    })
                }),
            fallback_symbol: function.symbol(db).clone(),
            variant_suffix: String::new(),
            disambiguator: mir::runtime_instance_symbol_key(db, function.instance(db)),
        })
        .collect::<Vec<_>>();
    let symbols = functions
        .iter()
        .zip(assign_function_symbols(db, &inputs))
        .map(|(function, symbol)| (function.instance(db), symbol))
        .collect();
    (symbols, wasm_import_overrides)
}

/// The function `function` lowers, unless it is synthetic or another body.
fn semantic_func<'db>(
    db: &'db DriverDataBase,
    function: RuntimeFunction<'db>,
) -> Option<Func<'db>> {
    match function
        .instance(db)
        .key(db)
        .semantic(db)?
        .key(db)
        .owner(db)
    {
        BodyOwner::Func(func, _) => Some(func),
        _ => None,
    }
}

/// An `extern` function's declaration and module, as in "`fn clock() -> i64`
/// in `std::native`".
fn describe_extern(db: &DriverDataBase, function: RuntimeFunction<'_>) -> String {
    let Some(func) = semantic_func(db, function) else {
        return describe_runtime_instance(db, function.instance(db));
    };
    // A module's path starts at its ingot, except in a standalone file.
    let mut module = module_path_components_for_scope(db, func.scope());
    if func.top_mod(db).ingot(db).kind(db) != IngotKind::StandAlone {
        module[0] = ingot_component_for_scope(db, func.scope());
    }
    format!(
        "`{}` in `{}`",
        func.pretty_print_prototype(db),
        module.join("::")
    )
}

fn describe_runtime_instance<'db>(
    db: &DriverDataBase,
    instance: mir::RuntimeInstance<'db>,
) -> String {
    let key = instance.key(db);
    match key.source(db) {
        RuntimeInstanceSource::Semantic(semantic) => {
            let owner = semantic.key(db).owner(db);
            let owner_desc = match owner {
                BodyOwner::Func(func, _) => func.name(db).to_opt().map_or_else(
                    || format!("func {func:?}"),
                    |name| format!("func {}", name.data(db)),
                ),
                BodyOwner::Const(const_) => format!("const {const_:?}"),
                BodyOwner::ModGenerate { .. }
                | BodyOwner::AnonConstBody { .. }
                | BodyOwner::Closure { .. } => format!("{owner:?}"),
                BodyOwner::ContractInit { contract } => contract.name(db).to_opt().map_or_else(
                    || format!("{owner:?}"),
                    |name| format!("contract-init {}", name.data(db)),
                ),
                BodyOwner::ContractRecvArm { contract, .. } => {
                    contract.name(db).to_opt().map_or_else(
                        || format!("{owner:?}"),
                        |name| format!("contract-recv {}", name.data(db)),
                    )
                }
            };
            format!("semantic owner={owner_desc} params={:?}", key.params(db))
        }
        RuntimeInstanceSource::Synthetic(spec) => {
            format!(
                "synthetic spec={:?} params={:?}",
                spec.spec(db),
                key.params(db)
            )
        }
    }
}

#[derive(Clone, Copy)]
enum EnumLoad {
    Value,
    Tag,
}

#[derive(Clone, Copy)]
enum SlotRoot {
    Ptr(ValueId, Type),
    Object(ValueId, Type),
}

enum PlaceTerminal<'db> {
    Reference {
        reference: MemoryReference,
        class: RuntimeClass<'db>,
    },
    StackPtr {
        addr: ValueId,
        class: RuntimeClass<'db>,
    },
    Ptr {
        addr: ValueId,
        space: AddressSpace,
        class: RuntimeClass<'db>,
        /// For a packed storage field, its bytes in the word at `addr`.
        lane: Option<PackedLane>,
    },
    Object {
        value: ValueId,
        class: RuntimeClass<'db>,
    },
    Const {
        value: ValueId,
        class: RuntimeClass<'db>,
    },
}

/// The bytes of a storage word that hold a packed scalar struct field.
#[derive(Clone, Copy, Debug)]
struct PackedLane {
    lane: StorageLane,
    /// Whether other fields share the word, so a write must preserve it.
    shared: bool,
    /// Whether the lane is read and written apart from the rest of its word
    /// (`FieldPlacement::partial`), so no reference can point at it.
    partial: bool,
}

impl PackedLane {
    /// The lane a reference of class `class` views: a packed contract
    /// field's, which MIR views as a lane only when it is partial.
    fn of_ref(class: &RuntimeClass<'_>) -> Option<Self> {
        ref_lane(class).map(|lane| Self {
            lane: lane.lane(),
            shared: lane.shared,
            partial: true,
        })
    }

    fn from_placement(placement: FieldPlacement) -> Option<Self> {
        placement.lane.map(|lane| Self {
            lane,
            shared: placement.shared,
            partial: placement.partial,
        })
    }
}

enum Lowered<T> {
    Value(T),
    Terminated,
}

#[derive(Clone)]
enum CopySource<'db> {
    Value {
        value: ValueId,
        class: RuntimeClass<'db>,
    },
    Object {
        value: ValueId,
        class: RuntimeClass<'db>,
    },
    Const {
        value: ValueId,
        class: RuntimeClass<'db>,
    },
    Ptr {
        addr: ValueId,
        space: AddressSpace,
        class: RuntimeClass<'db>,
        lane: Option<PackedLane>,
    },
}

struct FunctionLowerer<'ctx, 'db, 'a, I: 'static> {
    module: &'ctx mut ModuleLowerer<'db, 'a, I>,
    body: RuntimeBody<'db>,
    origin_owner: mir::origin::RuntimeInstanceOwnerKey,
    current_sections: Vec<mir::RuntimeSectionRef>,
    fb: FunctionBuilder<InstInserter>,
    prologue_block: BlockId,
    block_map: Vec<Option<BlockId>>,
    reachable_blocks: Vec<bool>,
    vars: FxHashMap<RLocalId, Variable>,
    slot_roots: FxHashMap<RLocalId, SlotRoot>,
    checked_indices: FxHashMap<(RLocalId, u64), ValueId>,
    /// The bounds checks of runtime indices (see `drop_dead_index_accesses`).
    index_checks: Vec<IndexCheck>,
    pending_enum_proof: Option<PendingEnumProof<'db>>,
    shared_helper_blocks: FxHashMap<SharedHelperKind, BlockId>,
    /// Instructions of shared helper blocks (see [`build_shared_helper`]).
    shared_helper_insts: FxHashSet<InstId>,
    shared_helpers: Vec<SharedHelperBlock>,
    shared_helper_index_by_block: FxHashMap<BlockId, usize>,
    /// Helpers requested while lowering the current statement.
    pending_shared_helpers: Vec<usize>,
    /// Whether the block being lowered ends by returning or reverting with
    /// memory data.
    block_ends_with_payload: bool,
    /// Origin of the runtime statement or terminator currently being lowered.
    current_origin: SemOrigin<'db>,
}

/// A bounds check of a runtime index: `block` ends with the branch to the
/// revert that `in_bounds`, the index compared with the length `len`, decides.
struct IndexCheck {
    block: BlockId,
    in_bounds: InstId,
    len: u64,
}

/// A block that several sites reuse by jumping to it (panic and revert
/// helpers). Its instructions belong to every requesting statement, so they
/// are attributed only when every request came from the same one.
struct SharedHelperBlock {
    insts: Vec<InstId>,
    origins: Vec<OriginExportKey>,
}

#[derive(Clone, Copy, PartialEq, Eq, Hash)]
struct PanicLocation {
    gv: GlobalVariableRef,
    len: usize,
}

#[derive(Clone, Copy, PartialEq, Eq, Hash)]
enum SharedHelperKind {
    EmptyRevert(Option<PanicLocation>),
    Panic(u64, Option<PanicLocation>),
}

#[derive(Clone, Copy)]
struct PendingEnumProof<'db> {
    // Sonatina proves value-enum extracts on a specific SSA value, so when the
    // runtime IR emits `EnumAssertVariant` as a standalone statement we must
    // reuse that exact materialization for the immediately following extract.
    local: RLocalId,
    variant: VariantId<'db>,
    value: ValueId,
}

impl<'ctx, 'db, 'a, I: LoweringInstSet + 'static> FunctionLowerer<'ctx, 'db, 'a, I> {
    fn new(
        module: &'ctx mut ModuleLowerer<'db, 'a, I>,
        body: RuntimeBody<'db>,
        func_ref: FuncRef,
    ) -> Result<Self, LowerError> {
        let current_sections = module.sections_for_function(body.owner).to_vec();
        let origin_owner =
            mir::origin::RuntimeInstanceOwnerKey::for_instance(module.db, body.owner);
        let mut fb = module.builder.func_builder::<InstInserter>(func_ref);
        let prologue_block = fb.append_block();
        let reachable_blocks = compute_reachable_blocks(&body);
        let block_map = reachable_blocks
            .iter()
            .enumerate()
            .map(|(idx, &reachable)| {
                reachable.then(|| {
                    let block = fb.append_block();
                    if let Some(unroll) = body.blocks[idx].unroll_hint {
                        let hint = if unroll {
                            sonatina_ir::LoopUnrollHint::Always
                        } else {
                            sonatina_ir::LoopUnrollHint::Never
                        };
                        fb.func.set_loop_unroll_hint(block, hint);
                    }
                    block
                })
            })
            .collect::<Vec<_>>();
        let vars = body
            .locals
            .iter()
            .enumerate()
            .filter_map(|(idx, local)| match local.root {
                RuntimeLocalRoot::Slot(_) => None,
                RuntimeLocalRoot::None
                | RuntimeLocalRoot::Ref(_)
                | RuntimeLocalRoot::Ptr { .. } => match &local.carrier {
                    mir::RuntimeCarrier::Value(class) => Some(
                        module
                            .ty_for_class(class)
                            .map(|ty| (RLocalId::from_u32(idx as u32), fb.declare_var(ty))),
                    ),
                    mir::RuntimeCarrier::Erased => None,
                },
            })
            .collect::<Result<FxHashMap<_, _>, _>>()?;
        Ok(Self {
            module,
            body,
            origin_owner,
            current_sections,
            fb,
            prologue_block,
            block_map,
            reachable_blocks,
            vars,
            slot_roots: FxHashMap::default(),
            checked_indices: FxHashMap::default(),
            index_checks: Vec::new(),
            pending_enum_proof: None,
            shared_helper_blocks: FxHashMap::default(),
            shared_helper_insts: FxHashSet::default(),
            shared_helpers: Vec::new(),
            shared_helper_index_by_block: FxHashMap::default(),
            pending_shared_helpers: Vec::new(),
            block_ends_with_payload: false,
            current_origin: SemOrigin::Synthetic,
        })
    }

    fn lower(mut self) -> Result<(), LowerError> {
        let entry_block = self.block_id(RBlockId::from_u32(0))?;
        self.fb.switch_to_block(self.prologue_block);
        self.initialize_locals().map_err(|err| {
            self.with_body_context(
                format!(
                    "while initializing locals for `{}`",
                    self.module.function_symbol(self.body.owner)
                ),
                None,
                None,
            )
            .wrap(err)
        })?;
        self.fb
            .insert_inst_no_result(Jump::new(self.module.inst_set(), entry_block));
        let blocks = self.body.blocks.clone();
        for (idx, block) in blocks.iter().enumerate() {
            if !self.reachable_blocks[idx] {
                continue;
            }
            self.checked_indices.clear();
            self.block_ends_with_payload = matches!(
                block.terminator,
                RTerminator::ReturnData { .. }
                    | RTerminator::Revert { .. }
                    | RTerminator::Panic { .. }
            );
            self.fb
                .switch_to_block(self.block_id(RBlockId::from_u32(idx as u32))?);
            let mut terminated = false;
            let constant_revert = (!self.module.traps_on_panic() && self.module.is_native_target())
                .then(|| constant_revert_payload(block))
                .flatten();
            let lowered_stmts = if self.module.traps_on_panic() {
                &block.stmts[..revert_payload_start(block)]
            } else if let Some((payload_start, _)) = &constant_revert {
                &block.stmts[..*payload_start]
            } else {
                &block.stmts[..]
            };
            for (stmt_idx, stmt) in lowered_stmts.iter().enumerate() {
                let block_id = RBlockId::from_u32(idx as u32);
                self.current_origin = self
                    .body
                    .stmt_origins
                    .get(idx)
                    .and_then(|origins| origins.get(stmt_idx))
                    .copied()
                    .unwrap_or(SemOrigin::Synthetic);
                let watermark = self.inst_watermark();
                let lowered = self.lower_stmt(stmt).map_err(|err| {
                    self.with_body_context(
                        format!(
                            "while lowering `{}` at bb{idx}[{stmt_idx}]",
                            self.module.function_symbol(self.body.owner)
                        ),
                        Some(block_id),
                        Some(stmt_idx),
                    )
                    .wrap(err)
                })?;
                if self.module.origins {
                    self.attach_origin_to_new_insts(
                        watermark,
                        self.runtime_stmt_origin(block_id, stmt_idx),
                    );
                }
                if matches!(lowered, Lowered::Terminated) {
                    self.pending_enum_proof = None;
                    terminated = true;
                    break;
                }
            }
            if terminated {
                continue;
            }
            self.pending_enum_proof = None;
            let block_id = RBlockId::from_u32(idx as u32);
            self.current_origin = self
                .body
                .terminator_origins
                .get(idx)
                .copied()
                .unwrap_or(SemOrigin::Synthetic);
            let watermark = self.inst_watermark();
            self.lower_terminator(
                &block.terminator,
                constant_revert.as_ref().map(|(_, bytes)| bytes.as_slice()),
            )
            .map_err(|err| {
                self.with_body_context(
                    format!(
                        "while lowering `{}` terminator at bb{idx}",
                        self.module.function_symbol(self.body.owner)
                    ),
                    Some(block_id),
                    None,
                )
                .wrap(err)
            })?;
            if self.module.origins {
                self.attach_origin_to_new_insts(
                    watermark,
                    self.runtime_terminator_origin(block_id),
                );
            }
        }
        if self.module.origins {
            self.attribute_single_user_shared_helpers();
        }
        self.fb.seal_all();
        self.drop_dead_index_accesses();
        self.fb.finish();
        Ok(())
    }

    /// The SSA builder resolves a local's value only when it seals the
    /// blocks, so an index read from a local can become a constant after its
    /// bounds check and access were emitted. A check whose index became an
    /// out-of-range constant always reverts: keep its revert edge and delete
    /// the blocks only the access reached, which index out of range.
    fn drop_dead_index_accesses(&mut self) {
        let inst_set = self.module.inst_set();
        let func = &mut self.fb.func;
        let dead: Vec<_> = mem::take(&mut self.index_checks)
            .into_iter()
            .filter(|check| {
                let lt = downcast::<&Lt>(inst_set, func.dfg.inst(check.in_bounds))
                    .expect("an index check compares with `lt`");
                matches!(
                    func.dfg.value(*lt.lhs()),
                    Value::Immediate { imm, .. }
                        if immediate_to_u64_index(*imm).is_none_or(|index| index >= check.len)
                )
            })
            .map(|check| check.block)
            .collect();
        if dead.is_empty() {
            return;
        }
        let mut editor = CfgEditor::new(func);
        for block in dead {
            // The branch takes its first edge, to the revert, out of bounds.
            editor.retain_out_edges(block, &[true, false]);
        }
        let reachable = editor.cfg().reachable_blocks();
        let unreachable: Vec<_> = editor
            .func()
            .layout
            .iter_block()
            .filter(|block| !reachable[*block])
            .collect();
        editor.delete_blocks_unreachable(&unreachable);
    }

    /// Instructions are arena-allocated with monotonically increasing ids and
    /// never erased during lowering, so the arena length is a watermark: every
    /// instruction created after it belongs to the statement being lowered.
    /// This keeps per-statement origin attachment O(new instructions) instead
    /// of snapshotting the full instruction set per statement.
    fn inst_watermark(&self) -> usize {
        self.fb.func.dfg.num_insts()
    }

    /// Build a block that every later site reuses by jumping to it. Its
    /// instructions must not inherit the attribution of whichever statement
    /// happened to create them first: that reports the first overflow site for
    /// every later one, over an exact attribution chain. They are held back
    /// here and attributed at the end of lowering only if every request came
    /// from the same statement (see `attribute_single_user_shared_helpers`).
    fn build_shared_helper(
        &mut self,
        build: impl FnOnce(&mut Self) -> Result<BlockId, LowerError>,
    ) -> Result<BlockId, LowerError> {
        // A helper's instructions are tracked only to attribute them.
        if !self.module.origins {
            return build(self);
        }
        let watermark = self.inst_watermark();
        let block = build(self)?;
        let insts = (watermark..self.fb.func.dfg.num_insts())
            .map(|index| InstId(index as u32))
            .inspect(|inst| {
                self.shared_helper_insts.insert(*inst);
            })
            .collect::<Vec<_>>();
        self.shared_helper_index_by_block
            .insert(block, self.shared_helpers.len());
        self.shared_helpers.push(SharedHelperBlock {
            insts,
            origins: Vec::new(),
        });
        self.request_shared_helper(block);
        Ok(block)
    }

    /// Record that the statement currently being lowered jumps to `block`.
    fn request_shared_helper(&mut self, block: BlockId) {
        if !self.module.origins {
            return;
        }
        let &index = self
            .shared_helper_index_by_block
            .get(&block)
            .expect("shared helper requests require registered ownership");
        if !self.pending_shared_helpers.contains(&index) {
            self.pending_shared_helpers.push(index);
        }
    }

    /// Attribute shared helper blocks whose every request came from one
    /// statement. A block with two or more requesting statements stays
    /// unattributed rather than naming one of them.
    fn attribute_single_user_shared_helpers(&mut self) {
        for helper in std::mem::take(&mut self.shared_helpers) {
            let [origin] = helper.origins.as_slice() else {
                continue;
            };
            let frontend_origin: Arc<str> = Arc::from(
                serde_json::to_string(origin).expect("OriginExportKey serialization cannot fail"),
            );
            for inst in helper.insts {
                self.fb
                    .func
                    .set_inst_frontend_origin(inst, Arc::clone(&frontend_origin));
            }
        }
    }

    fn attach_origin_to_new_insts(&mut self, watermark: usize, origin: OriginExportKey) {
        for index in std::mem::take(&mut self.pending_shared_helpers) {
            let helper = &mut self.shared_helpers[index];
            if !helper.origins.contains(&origin) {
                helper.origins.push(origin.clone());
            }
        }

        let new_insts = (watermark..self.fb.func.dfg.num_insts())
            .map(|index| InstId(index as u32))
            .filter(|inst| !self.shared_helper_insts.contains(inst))
            .collect::<Vec<_>>();
        if new_insts.is_empty() {
            return;
        }

        let frontend_origin: Arc<str> = Arc::from(
            serde_json::to_string(&origin).expect("OriginExportKey serialization cannot fail"),
        );
        for inst in new_insts {
            self.fb
                .func
                .set_inst_frontend_origin(inst, Arc::clone(&frontend_origin));
        }
    }

    fn runtime_stmt_origin(&self, block: RBlockId, stmt_idx: usize) -> OriginExportKey {
        mir::origin::RuntimeStmtOrigin::new(
            self.body.owner,
            mir::origin::RuntimeStmtSite::new(
                block,
                mir::origin::RuntimeStmtIndex::from_u32(stmt_idx as u32),
            ),
        )
        .export_key(&self.origin_owner)
    }

    fn runtime_terminator_origin(&self, block: RBlockId) -> OriginExportKey {
        mir::origin::RuntimeTerminatorOrigin::new(
            self.body.owner,
            mir::origin::RuntimeTerminatorSite::new(block),
        )
        .export_key(&self.origin_owner)
    }

    fn block_id(&self, block: RBlockId) -> Result<BlockId, LowerError> {
        self.block_map
            .get(block.as_u32() as usize)
            .copied()
            .flatten()
            .ok_or_else(|| {
                LowerError::Internal(format!(
                    "reachable runtime block {block:?} was not assigned a Sonatina block"
                ))
            })
    }

    fn with_body_context(
        &self,
        context: String,
        block: Option<RBlockId>,
        stmt: Option<usize>,
    ) -> LowerBodyContext<'_, 'db> {
        LowerBodyContext {
            db: self.module.db,
            body: &self.body,
            context,
            block,
            stmt,
        }
    }

    fn initialize_locals(&mut self) -> Result<(), LowerError> {
        let locals = self.body.locals.clone();
        for (idx, local) in locals.iter().enumerate() {
            let local_id = RLocalId::from_u32(idx as u32);
            match &local.root {
                RuntimeLocalRoot::None
                | RuntimeLocalRoot::Ref(_)
                | RuntimeLocalRoot::Ptr { .. } => {}
                RuntimeLocalRoot::Slot(class) => {
                    let class_ty = self.module.ty_for_class(class)?;
                    let root = match class {
                        RuntimeClass::Scalar(_)
                        | RuntimeClass::AggregateValue { .. }
                        | RuntimeClass::Ref {
                            kind: RefKind::Native,
                            ..
                        } => {
                            // Native slot borrows can publish their address in a
                            // descriptor, so the slot is an object to export.
                            SlotRoot::Object(
                                self.fb.insert_inst(
                                    ObjAlloc::new(self.module.inst_set(), class_ty),
                                    self.fb.module_builder.objref_type(class_ty),
                                ),
                                class_ty,
                            )
                        }
                        RuntimeClass::Ref { .. } | RuntimeClass::RawAddr { .. } => SlotRoot::Ptr(
                            {
                                let ptr_ty = self.fb.ptr_type(class_ty);
                                self.fb.insert_inst(
                                    Alloca::new(self.module.inst_set(), class_ty),
                                    ptr_ty,
                                )
                            },
                            class_ty,
                        ),
                    };
                    self.slot_roots.insert(local_id, root);
                }
            }
        }

        // A view, `mut` or effect parameter's object belongs to this call
        // alone, or nothing writes it during the call.
        if !self.module.argument_packs.contains_key(&self.body.owner) {
            let accesses = runtime_param_accesses(self.module.db, self.body.key);
            for (idx, access) in accesses.into_iter().enumerate() {
                if access.is_some()
                    && let Some(&arg) = self.fb.func.arg_values.get(idx)
                    && self.fb.type_of(arg).is_obj_ref(&self.fb.module_builder.ctx)
                {
                    self.fb.func.set_noalias_arg(arg);
                }
            }
        }

        let params = self.body.signature.params.clone();
        for (idx, param) in params.iter().enumerate() {
            let local = param.local;
            let arg = self.body_signature_arg(idx)?;
            if self.slot_roots.contains_key(&local) {
                self.store_whole_local(local, arg)?;
            } else if let Some(&var) = self.vars.get(&local) {
                self.fb.def_var(var, arg);
            }
        }
        Ok(())
    }

    fn body_signature_arg(&mut self, idx: usize) -> Result<ValueId, LowerError> {
        if self.module.argument_packs.contains_key(&self.body.owner) {
            let pack = self.fb.func.arg_values[0];
            let class = self.body.signature.params[idx].class.clone();
            let ty = self.module.ty_for_class(&class)?;
            let field = self.argument_pack_field(pack, idx, ty);
            return Ok(self
                .fb
                .insert_inst(ObjLoad::new(self.module.inst_set(), field), ty));
        }
        self.fb
            .func
            .arg_values
            .get(idx)
            .copied()
            .ok_or_else(|| LowerError::Internal(format!("missing arg value {idx}")))
    }

    fn argument_pack_field(&mut self, pack: ValueId, idx: usize, ty: Type) -> ValueId {
        let index = self.index_value(idx as u64);
        let field_ty = self.fb.module_builder.objref_type(ty);
        self.fb.insert_inst(
            ObjProj::new(self.module.inst_set(), smallvec![pack, index]),
            field_ty,
        )
    }

    fn lower_call_args(
        &mut self,
        callee: RuntimeInstance<'db>,
        args: &[RLocalId],
    ) -> Result<SmallVec<[ValueId; 8]>, LowerError> {
        let Some(&pack_ty) = self.module.argument_packs.get(&callee) else {
            let (params, _) = self.module.signature_tys(callee)?;
            let mut values = args
                .iter()
                .zip(&params)
                .map(|(arg, ty)| {
                    let value = self.local_value(*arg)?;
                    self.coerce_value_to_ty(value, *ty)
                })
                .collect::<Result<SmallVec<_>, _>>()?;
            // A variadic call passes its extra arguments as they are, each a
            // value C takes.
            for arg in args.get(params.len()..).unwrap_or_default() {
                let value = self.local_value(*arg)?;
                let ty = self.fb.type_of(value);
                if !is_c_abi_value(&ty, &self.fb.module_builder.ctx) {
                    return Err(LowerError::Internal(format!(
                        "a variadic call passes an extra argument of type {ty:?}, which C does not take"
                    )));
                }
                values.push(value);
            }
            return Ok(values);
        };
        let ref_ty = self.fb.module_builder.objref_type(pack_ty);
        let pack = self
            .fb
            .insert_inst(ObjAlloc::new(self.module.inst_set(), pack_ty), ref_ty);
        for (idx, arg) in args.iter().enumerate() {
            let value = self.local_value(*arg)?;
            let ty = self.fb.func.dfg.value_ty(value);
            let field = self.argument_pack_field(pack, idx, ty);
            self.fb
                .insert_inst_no_result(ObjStore::new(self.module.inst_set(), field, value));
        }
        Ok(smallvec![pack])
    }

    fn lower_stmt(&mut self, stmt: &RStmt<'db>) -> Result<Lowered<()>, LowerError> {
        match stmt {
            RStmt::Assign { dst, expr } => {
                let Lowered::Value(value) = self.lower_expr(expr, Some(*dst))? else {
                    self.pending_enum_proof = None;
                    return Ok(Lowered::Terminated);
                };
                self.assign_local(*dst, value)?;
                if matches!(expr, RExpr::Builtin(_) | RExpr::Call { .. }) {
                    self.checked_indices.clear();
                } else {
                    self.checked_indices.retain(|(local, _), _| local != dst);
                }
                self.pending_enum_proof = None;
            }
            RStmt::AssertIndexInBounds { index, len } => {
                self.checked_index_source(*len, index)?;
                self.pending_enum_proof = None;
            }
            RStmt::EnumAssertVariant { value, variant } => {
                let materialized = self.local_value(*value)?;
                self.fb.insert_inst_no_result(EnumAssertVariant::new(
                    self.module.inst_set(),
                    materialized,
                    self.variant_ref(*variant)?,
                ));
                self.pending_enum_proof = Some(PendingEnumProof {
                    local: *value,
                    variant: *variant,
                    value: materialized,
                });
            }
            RStmt::Store { dst, src } => {
                let src = self.local_value(*src)?;
                if matches!(self.store_to_place(dst, src)?, Lowered::Terminated) {
                    self.pending_enum_proof = None;
                    return Ok(Lowered::Terminated);
                }
                self.checked_indices.clear();
                self.pending_enum_proof = None;
            }
            RStmt::CopyInto { dst, src } => {
                if matches!(self.copy_into_place(dst, *src)?, Lowered::Terminated) {
                    self.pending_enum_proof = None;
                    return Ok(Lowered::Terminated);
                }
                self.checked_indices.clear();
                self.pending_enum_proof = None;
            }
            RStmt::EnumSetTag { root, variant }
                if matches!(
                    self.body.value_class(*root),
                    Some(RuntimeClass::Ref {
                        kind: RefKind::Native,
                        ..
                    })
                ) =>
            {
                let object = self.local_value(*root)?;
                let reference = self.load_memory_reference(object)?;
                let Layout::Enum(layout) = variant.enum_layout.data(self.module.db) else {
                    unreachable!("enum tag requires enum layout");
                };
                let tag = self.index_value(variant.index.into());
                self.store_referent(reference, &RuntimeClass::Scalar(layout.tag), tag)?;
                self.checked_indices.clear();
                self.pending_enum_proof = None;
            }
            RStmt::EnumSetTag { root, variant } => {
                let object = self.local_value(*root)?;
                self.fb.insert_inst_no_result(EnumSetTag::new(
                    self.module.inst_set(),
                    object,
                    self.variant_ref(*variant)?,
                ));
                self.checked_indices.clear();
                self.pending_enum_proof = None;
            }
            RStmt::EnumWriteVariant {
                root,
                variant,
                fields,
            } if matches!(
                self.body.value_class(*root),
                Some(RuntimeClass::Ref {
                    kind: RefKind::Native,
                    ..
                })
            ) =>
            {
                let object = self.local_value(*root)?;
                let values = fields
                    .iter()
                    .map(|value| self.local_value(*value))
                    .collect::<Result<SmallVec<[ValueId; 2]>, _>>()?;
                let class = RuntimeClass::AggregateValue {
                    layout: variant.enum_layout,
                };
                let ty = self.module.ty_for_class(&class)?;
                let value = self.fb.insert_inst(
                    EnumMake::new(
                        self.module.inst_set(),
                        ty,
                        self.variant_ref(*variant)?,
                        values,
                    ),
                    ty,
                );
                let reference = self.load_memory_reference(object)?;
                self.store_referent(reference, &class, value)?;
                self.checked_indices.clear();
                self.pending_enum_proof = None;
            }
            RStmt::EnumWriteVariant {
                root,
                variant,
                fields,
            } => {
                let object = self.local_value(*root)?;
                let values = fields
                    .iter()
                    .map(|value| self.local_value(*value))
                    .collect::<Result<SmallVec<[ValueId; 2]>, _>>()?;
                self.fb.insert_inst_no_result(EnumWriteVariant::new(
                    self.module.inst_set(),
                    object,
                    self.variant_ref(*variant)?,
                    values,
                ));
                self.checked_indices.clear();
                self.pending_enum_proof = None;
            }
            RStmt::End { .. } => {
                return Err(LowerError::Internal(
                    "projection sessions are inlined before code generation".into(),
                ));
            }
            RStmt::HoldLane { .. } | RStmt::ReleaseLane { .. } => {
                return Err(LowerError::Internal(
                    "lane holds are resolved before code generation".into(),
                ));
            }
        }
        Ok(Lowered::Value(()))
    }

    fn lower_expr(
        &mut self,
        expr: &RExpr<'db>,
        dst: Option<RLocalId>,
    ) -> Result<Lowered<ValueId>, LowerError> {
        let value = match expr {
            RExpr::Use(value) => {
                let lowered = self.local_value(*value)?;
                if let Some(dst) = dst
                    && let (Some(source), Some(target)) = (
                        self.body.value_class(*value).cloned(),
                        self.body.value_class(dst).cloned(),
                    )
                    && source != target
                    && source.shares_runtime_rep_with(self.module.db, &target)
                {
                    self.retype_value_for_class(lowered, &source, &target)?
                } else {
                    lowered
                }
            }
            RExpr::ConstScalar(value) => self.fb.make_imm_value(
                self.module
                    .immediate_for_const(value, dst.and_then(|dst| self.body.value_class(dst)))?,
            ),
            RExpr::Placeholder { class } => self.unread_value(class)?,
            RExpr::Builtin(builtin) => {
                let value = self.lower_builtin(builtin)?;
                self.coerce_to_dst(value, dst)?
            }
            RExpr::Unary { op, value } => {
                let value = self.local_value(*value)?;
                let dst_class = dst
                    .and_then(|dst| self.body.value_class(dst).cloned())
                    .ok_or_else(|| {
                        LowerError::Internal("unary expr missing destination class".to_string())
                    })?;
                self.lower_unary(*op, value, &dst_class)?
            }
            RExpr::Binary { op, lhs, rhs } => {
                let lhs_class = self.body.value_class(*lhs).cloned().ok_or_else(|| {
                    LowerError::Internal("binary lhs missing runtime class".to_string())
                })?;
                let lhs = self.local_value(*lhs)?;
                let rhs = self.local_value(*rhs)?;
                self.lower_binary(*op, lhs, rhs, &lhs_class)?
            }
            RExpr::Cast { value, to } => {
                let signed = self
                    .body
                    .value_class(*value)
                    .is_some_and(RuntimeClass::is_signed_scalar);
                let value = self.local_value(*value)?;
                let ty = self.module.scalar_repr_ty(to);
                let ctx = &self.fb.module_builder.ctx;
                let address = self.module.address_int_ty(AddressSpace::Memory);
                // A pointer converts to and from an integer through its address.
                match (self.fb.type_of(value).is_pointer(ctx), ty.is_pointer(ctx)) {
                    (false, false) => self.cast_scalar_with_signedness(value, ty, signed)?,
                    (true, false) => {
                        let address = self.coerce_value_to_ty(value, address)?;
                        self.cast_scalar(address, ty)?
                    }
                    (false, true) => {
                        let address = self.cast_scalar_with_signedness(value, address, signed)?;
                        self.coerce_value_to_ty(address, ty)?
                    }
                    (true, true) => self.coerce_value_to_ty(value, ty)?,
                }
            }
            RExpr::ConstRef { region, .. } => {
                let gv = self.module.lower_const_region(*region)?;
                let gv_ty = gv.ty(&self.fb.module_builder.ctx);
                self.fb.insert_inst(
                    ConstRef::new(self.module.inst_set(), gv.into()),
                    self.fb.module_builder.constref_type(gv_ty),
                )
            }
            RExpr::AllocObject { layout } => {
                let layout_ty = self.module.ty_for_layout(*layout)?;
                self.fb.insert_inst(
                    ObjAlloc::new(self.module.inst_set(), layout_ty),
                    self.fb.module_builder.objref_type(layout_ty),
                )
            }
            RExpr::MaterializeToObject { src } => {
                let src_value = self.local_value(*src)?;
                let dst_local = dst.ok_or_else(|| {
                    LowerError::Internal("materialize-to-object missing destination".to_string())
                })?;
                let class = self.body.value_class(dst_local).ok_or_else(|| {
                    LowerError::Internal(
                        "materialize-to-object missing destination class".to_string(),
                    )
                })?;
                let RuntimeClass::Ref {
                    pointee,
                    kind: RefKind::Object,
                    ..
                } = class
                else {
                    return Err(LowerError::Internal(
                        "materialize-to-object destination is not an object ref".to_string(),
                    ));
                };
                let RuntimeClass::AggregateValue { layout } = **pointee else {
                    return Err(LowerError::Internal(
                        "materialize-to-object destination is not aggregate-backed".to_string(),
                    ));
                };
                let layout_ty = self.module.ty_for_layout(layout)?;
                let object = self.fb.insert_inst(
                    ObjAlloc::new(self.module.inst_set(), layout_ty),
                    self.fb.module_builder.objref_type(layout_ty),
                );
                let source = self.copy_source_for_local(*src, src_value)?;
                self.copy_source_into_object(
                    source,
                    &RuntimeClass::AggregateValue { layout },
                    object,
                )?;
                object
            }
            RExpr::MaterializePlaceToObject { place } => {
                return self.materialize_place_to_object(place, dst);
            }
            RExpr::NativeRef { value } => {
                let class = self.body.value_class(*value).cloned().ok_or_else(|| {
                    LowerError::Internal("native reference requires a source class".into())
                })?;
                let value = self.local_value(*value)?;
                match class {
                    RuntimeClass::Ref {
                        kind: RefKind::Native,
                        ..
                    } => value,
                    RuntimeClass::Ref {
                        kind: RefKind::Const,
                        pointee,
                        ..
                    } => {
                        // Const views have no mutable object identity. Realize their
                        // immutable value in native storage when a stored reference
                        // first needs a numeric address; scalar projections work too.
                        let (object, _) = self.materialize_const_object(value, &pointee)?;
                        self.export_object_reference(object)?
                    }
                    RuntimeClass::Ref {
                        kind:
                            RefKind::Object
                            | RefKind::Provider {
                                space: AddressSpace::Memory,
                                ..
                            },
                        ..
                    } => self.export_object_reference(value)?,
                    RuntimeClass::Ref {
                        kind: RefKind::Provider { space, .. },
                        ..
                    }
                    | RuntimeClass::RawAddr { space, .. } => {
                        self.store_raw_reference(value, space)?
                    }
                    _ => {
                        return Err(LowerError::Internal(
                            "native reference requires a materialized source".into(),
                        ));
                    }
                }
            }
            RExpr::ProviderRefFromRaw { raw, space, .. } => {
                let value = self.local_value(*raw)?;
                if *space == AddressSpace::Memory {
                    return Err(LowerError::Unsupported(
                        "memory provider reconstruction from raw addresses is not supported"
                            .to_string(),
                    ));
                }
                value
            }
            RExpr::ObjectFromRaw { raw } => {
                let class = dst
                    .and_then(|dst| self.body.value_class(dst))
                    .cloned()
                    .ok_or_else(|| {
                        LowerError::Internal("object view requires a destination class".into())
                    })?;
                let RuntimeClass::Ref { pointee, .. } = class else {
                    return Err(LowerError::Internal(
                        "object view destination is not a reference".into(),
                    ));
                };
                let pointee_ty = self.module.ty_for_class(&pointee)?;
                let raw = self.local_value(*raw)?;
                let ptr_ty = self.fb.ptr_type(pointee_ty);
                let ptr = self.coerce_value_to_ty(raw, ptr_ty)?;
                self.fb.insert_inst(
                    ObjFromPtr::new(self.module.inst_set(), ptr),
                    self.fb.module_builder.objref_type(pointee_ty),
                )
            }
            RExpr::WordToRawAddr { value, .. } => self.local_value(*value)?,
            RExpr::ProviderRefToRaw { value } => self.local_value(*value)?,
            RExpr::RetagRef { value } => self.local_value(*value)?,
            RExpr::AddrOf { place } => return self.addr_of_place(place, dst),
            RExpr::Load { place } => return self.load_from_place(place),
            RExpr::AggregateExtract { value, index } => {
                let value = self.local_value(*value)?;
                let dst_local = dst.ok_or_else(|| {
                    LowerError::Internal("aggregate extract missing destination".to_string())
                })?;
                let class = self.body.value_class(dst_local).cloned().ok_or_else(|| {
                    LowerError::Internal("aggregate extract missing destination class".to_string())
                })?;
                self.extract_aggregate_field(value, *index as usize, &class)?
            }
            RExpr::AggregateMake { layout, fields } => {
                self.make_aggregate_value(*layout, fields)?
            }
            RExpr::ZeroAggregate { layout } => {
                let ty = self.module.ty_for_layout(*layout)?;
                zero_for_type(&mut self.fb, ty)
            }
            RExpr::Call { callee, args } => {
                let callee_ref = self.module.func_ref(*callee)?;
                let args = self.lower_call_args(*callee, args)?;
                let (_, ret) = self.module.signature_tys(*callee)?;
                if let Some(ret_ty) = ret {
                    let value = self
                        .fb
                        .insert_inst(Call::new(self.module.inst_set(), callee_ref, args), ret_ty);
                    self.coerce_to_dst(value, dst)?
                } else {
                    self.fb.insert_inst_no_result(Call::new(
                        self.module.inst_set(),
                        callee_ref,
                        args,
                    ));
                    zero_for_type(&mut self.fb, Type::Unit)
                }
            }
            RExpr::EnumMake {
                layout,
                variant,
                fields,
            } => {
                let values = fields
                    .iter()
                    .map(|field| self.local_value(*field))
                    .collect::<Result<SmallVec<[ValueId; 2]>, _>>()?;
                self.fb.insert_inst(
                    EnumMake::new(
                        self.module.inst_set(),
                        self.module.ty_for_layout(*layout)?,
                        self.variant_ref(*variant)?,
                        values,
                    ),
                    self.module.ty_for_layout(*layout)?,
                )
            }
            RExpr::EnumTagOfValue { value } => {
                let enum_value = self.local_value(*value)?;
                let ty = dst
                    .and_then(|dst| self.body.value_class(dst))
                    .map(|class| self.module.ty_for_class(class))
                    .transpose()?
                    .unwrap_or(Type::I256);
                self.fb
                    .insert_inst(EnumTag::new(self.module.inst_set(), enum_value), ty)
            }
            RExpr::EnumIsVariant { value, variant } => {
                let value = self.local_value(*value)?;
                let variant = self.variant_ref(*variant)?;
                self.fb.insert_inst(
                    EnumIsVariant::new(self.module.inst_set(), value, variant),
                    Type::I1,
                )
            }
            RExpr::EnumExtract {
                value,
                variant,
                field,
            } => {
                let value = self
                    .pending_enum_proof
                    .and_then(|proof| {
                        (proof.local == *value && proof.variant == *variant).then_some(proof.value)
                    })
                    .map_or_else(|| self.local_value(*value), Ok)?;
                let variant = self.variant_ref(*variant)?;
                let field = self.index_value(field.0.into());
                let dst = dst.ok_or_else(|| {
                    LowerError::Internal("enum extract missing destination".to_string())
                })?;
                let ty = self.local_ty(dst)?;
                self.fb.insert_inst(
                    EnumExtract::new(self.module.inst_set(), value, variant, field),
                    ty,
                )
            }
            RExpr::EnumGetTag { place } => {
                let Lowered::Value((terminal, class)) = self.resolve_place_full(place)? else {
                    return Ok(Lowered::Terminated);
                };
                let RuntimeClass::AggregateValue { layout } = class else {
                    return Err(LowerError::Internal(
                        "enum get-tag requires an aggregate place".into(),
                    ));
                };
                let Layout::Enum(data) = layout.data(self.module.db) else {
                    return Err(LowerError::Internal(
                        "enum get-tag requires enum layout".into(),
                    ));
                };
                let ty = self.module.enum_tag_ty(layout)?;
                match terminal {
                    PlaceTerminal::Reference { reference, .. } => {
                        self.load_referent_enum_tag(reference, layout)?
                    }
                    PlaceTerminal::Ptr { addr, space, .. } => self.load_enum_from_ptr(
                        addr,
                        ReferentLayout::Raw(space),
                        layout,
                        &data,
                        EnumLoad::Tag,
                    )?,
                    PlaceTerminal::StackPtr { addr, .. } => self.load_enum_from_ptr(
                        addr,
                        ReferentLayout::Object,
                        layout,
                        &data,
                        EnumLoad::Tag,
                    )?,
                    PlaceTerminal::Object { value, .. } => self
                        .fb
                        .insert_inst(EnumGetTag::new(self.module.inst_set(), value), ty),
                    PlaceTerminal::Const { value, .. } => {
                        let value = self.fb.insert_inst(
                            ConstLoad::new(self.module.inst_set(), value),
                            self.module.ty_for_layout(layout)?,
                        );
                        self.fb
                            .insert_inst(EnumTag::new(self.module.inst_set(), value), ty)
                    }
                }
            }
            RExpr::EnumAssertVariantRef { root, variant }
                if matches!(
                    self.body.value_class(*root),
                    Some(RuntimeClass::Ref {
                        kind: RefKind::Native,
                        ..
                    })
                ) =>
            {
                let root = self.local_value(*root)?;
                let reference = self.load_memory_reference(root)?;
                let tag = self.load_referent_enum_tag(reference, variant.enum_layout)?;
                let expected = self.fb.make_imm_value(
                    self.module
                        .enum_tag_immediate(variant.enum_layout, variant.index)?,
                );
                let done = self.fb.append_block();
                let invalid = self.fb.append_block();
                self.fb.insert_inst_no_result(BrTable::new(
                    self.module.inst_set(),
                    tag,
                    Some(invalid),
                    vec![(expected, done)],
                ));
                self.fb.switch_to_block(invalid);
                self.fb
                    .insert_inst_no_result(Unreachable::new(self.module.inst_set()));
                self.fb.switch_to_block(done);
                root
            }
            RExpr::EnumAssertVariantRef { root, variant } => {
                let root = self.local_value(*root)?;
                let variant = self.variant_ref(*variant)?;
                let dst = dst.ok_or_else(|| {
                    LowerError::Internal("enum assert missing destination".to_string())
                })?;
                let ty = self.local_ty(dst)?;
                self.fb.insert_inst(
                    EnumAssertVariantRef::new(self.module.inst_set(), root, variant),
                    ty,
                )
            }
        };
        Ok(Lowered::Value(value))
    }

    /// `1` when `value < limit` and `0` otherwise, as an i256.
    fn lower_below(&mut self, value: ValueId, limit: u64) -> ValueId {
        let inst_set = self.module.inst_set();
        let limit = self.fb.make_imm_value(I256::from(limit));
        let below = self
            .fb
            .insert_inst(Lt::new(inst_set, value, limit), Type::I1);
        self.fb
            .insert_inst(Zext::new(inst_set, below, Type::I256), Type::I256)
    }

    /// Byte `pos` of `value`, counting from the most significant, as the EVM's
    /// `BYTE`: zero when `pos` is past the word.
    fn lower_byte(&mut self, pos: ValueId, value: ValueId) -> ValueId {
        let inst_set = self.module.inst_set();
        let in_word = self.lower_below(pos, 32);
        let three = self.fb.make_imm_value(I256::from(3u64));
        let bits = self
            .fb
            .insert_inst(Shl::new(inst_set, three, pos), Type::I256);
        let raised = self
            .fb
            .insert_inst(Shl::new(inst_set, bits, value), Type::I256);
        let top_byte = self.fb.make_imm_value(I256::from(248u64));
        let byte = self
            .fb
            .insert_inst(Shr::new(inst_set, top_byte, raised), Type::I256);
        self.fb
            .insert_inst(Mul::new(inst_set, in_word, byte), Type::I256)
    }

    /// `value` sign-extended from its byte `byte`, counting from the least
    /// significant, as the EVM's `SIGNEXTEND`: unchanged when `byte` is the
    /// word's top byte or past it.
    fn lower_sign_extend(&mut self, byte: ValueId, value: ValueId) -> ValueId {
        let inst_set = self.module.inst_set();
        let extends = self.lower_below(byte, 31);
        let thirty_one = self.fb.make_imm_value(I256::from(31u64));
        let bytes = self
            .fb
            .insert_inst(Sub::new(inst_set, thirty_one, byte), Type::I256);
        let three = self.fb.make_imm_value(I256::from(3u64));
        let bits = self
            .fb
            .insert_inst(Shl::new(inst_set, three, bytes), Type::I256);
        let bits = self
            .fb
            .insert_inst(Mul::new(inst_set, extends, bits), Type::I256);
        let raised = self
            .fb
            .insert_inst(Shl::new(inst_set, bits, value), Type::I256);
        self.fb
            .insert_inst(Sar::new(inst_set, bits, raised), Type::I256)
    }

    fn lower_builtin(&mut self, builtin: &RuntimeBuiltin<'db>) -> Result<ValueId, LowerError> {
        Ok(match builtin {
            // The EVM's word loads and stores are big-endian; native ones
            // swap the bytes of the little-endian word.
            RuntimeBuiltin::Mload { addr } => {
                let addr = self.local_value(*addr)?;
                let word = self.fb.insert_inst(
                    Mload::new(self.module.inst_set(), addr, Type::I256),
                    Type::I256,
                );
                if self.module.is_native_target() {
                    self.fb
                        .insert_inst(Bswap::new(self.module.inst_set(), word), Type::I256)
                } else {
                    word
                }
            }
            RuntimeBuiltin::Mstore { addr, value } => {
                let addr = self.local_value(*addr)?;
                let mut value = self.local_value(*value)?;
                if self.module.is_native_target() {
                    value = self
                        .fb
                        .insert_inst(Bswap::new(self.module.inst_set(), value), Type::I256);
                }
                self.fb.insert_inst_no_result(Mstore::new(
                    self.module.inst_set(),
                    addr,
                    value,
                    Type::I256,
                ));
                zero_for_type(&mut self.fb, Type::Unit)
            }
            RuntimeBuiltin::StoreConstBytes { dst, bytes } => {
                let dst = self.local_value(*dst)?;
                let code_copy = self.module.required_inst::<EvmCodeCopy>().ok();
                match code_copy {
                    // A payload the block then returns or reverts with stays
                    // word stores: Sonatina keeps such stores out of the
                    // memory plan, but not a copy, which also reads code.
                    Some(code_copy)
                        if bytes.len() >= MIN_CODE_COPY_BYTES && !self.block_ends_with_payload =>
                    {
                        // The copy writes the bytes alone; zero the last word
                        // first for the padding after them.
                        if bytes.len() % 32 != 0 {
                            let addr =
                                self.offset_address_unscaled(dst, (bytes.len() / 32 * 32) as u64)?;
                            let zero = self.fb.make_imm_value(I256::zero());
                            self.fb.insert_inst_no_result(Mstore::new(
                                self.module.inst_set(),
                                addr,
                                zero,
                                Type::I256,
                            ));
                        }
                        let gv = self.module.const_bytes_global(bytes);
                        let offset = self.fb.insert_inst(
                            SymAddr::new(self.module.inst_set(), SymbolRef::Global(gv)),
                            Type::I256,
                        );
                        let len = self.index_value(bytes.len() as u64);
                        self.fb
                            .insert_inst_no_result(EvmCodeCopy::new(code_copy, dst, offset, len));
                    }
                    _ => {
                        // A word store writes the word big-endian on the EVM,
                        // and little-endian on the native targets.
                        let native = self.module.is_native_target();
                        for (idx, chunk) in bytes.chunks(32).enumerate() {
                            let mut word = [0; 32];
                            word[..chunk.len()].copy_from_slice(chunk);
                            let value = self.fb.make_imm_value(if native {
                                I256::from_le_bytes(&word)
                            } else {
                                I256::from_be_bytes(&word)
                            });
                            let addr = self.offset_address_unscaled(dst, 32 * idx as u64)?;
                            self.fb.insert_inst_no_result(Mstore::new(
                                self.module.inst_set(),
                                addr,
                                value,
                                Type::I256,
                            ));
                        }
                    }
                }
                zero_for_type(&mut self.fb, Type::Unit)
            }
            RuntimeBuiltin::Mstore8 { addr, value } => {
                let addr = self.local_value(*addr)?;
                let value = self.local_value(*value)?;
                let value = self.cast_scalar(value, Type::I8)?;
                self.fb.insert_inst_no_result(EvmMstore8::new(
                    self.module.required_inst::<EvmMstore8>()?,
                    addr,
                    value,
                ));
                zero_for_type(&mut self.fb, Type::Unit)
            }
            RuntimeBuiltin::Mcopy { dst, src, len } => {
                let dst = self.local_value(*dst)?;
                let src = self.local_value(*src)?;
                let len = self.local_value(*len)?;
                if self.module.is_native_target() {
                    let inst_set = self.module.inst_set();
                    // An empty raw copy accesses neither address, so its
                    // addresses may be null or dangling.
                    let copy = self.fb.append_block();
                    let done = self.fb.append_block();
                    let empty = self.fb.insert_inst(IsZero::new(inst_set, len), Type::I1);
                    self.fb
                        .insert_inst_no_result(Br::new(inst_set, empty, done, copy));
                    self.fb.switch_to_block(copy);
                    // Reject a byte range that wraps the address space.
                    let usize_ty = self.module.address_int_ty(AddressSpace::Memory);
                    let max = if usize_ty == Type::I32 {
                        self.fb.make_imm_value(u32::MAX)
                    } else {
                        self.fb.make_imm_value(u64::MAX)
                    };
                    let len = self.coerce_value_to_ty(len, usize_ty)?;
                    for address in [dst, src] {
                        let address = self.coerce_value_to_ty(address, usize_ty)?;
                        let available = self
                            .fb
                            .insert_inst(Sub::new(inst_set, max, address), usize_ty);
                        let invalid = self
                            .fb
                            .insert_inst(Gt::new(inst_set, len, available), Type::I1);
                        self.emit_empty_revert(invalid)?;
                    }
                    self.fb.insert_inst_no_result(Memcopy::new(
                        self.module.required_inst::<Memcopy>()?,
                        dst,
                        src,
                        len,
                    ));
                    self.fb.insert_inst_no_result(Jump::new(inst_set, done));
                    self.fb.switch_to_block(done);
                } else {
                    self.fb.insert_inst_no_result(EvmMcopy::new(
                        self.module.required_inst::<EvmMcopy>()?,
                        dst,
                        src,
                        len,
                    ));
                }
                zero_for_type(&mut self.fb, Type::Unit)
            }
            RuntimeBuiltin::ZeroMem { dst, len } => {
                let dst = self.local_value(*dst)?;
                let len = self.local_value(*len)?;
                self.fb
                    .insert_inst_no_result(Memzero::new(self.module.inst_set(), dst, len));
                zero_for_type(&mut self.fb, Type::Unit)
            }
            RuntimeBuiltin::ReadPaddedWord { ptr, len } => {
                let ptr = self.local_value(*ptr)?;
                let len = self.local_value(*len)?;
                let inst_set = self.module.inst_set();
                // On EVM a constant length picks its read here, so no
                // `evm_mload_bytes` of more than 32 bytes is emitted even on a
                // path the length rules out.
                if !self.module.is_native_target()
                    && let Some(imm) = self.fb.func.dfg.value_imm(len)
                {
                    return if imm.as_i256() < I256::from(32u64) {
                        self.read_short_word(ptr, len)
                    } else {
                        Ok(self
                            .fb
                            .insert_inst(Mload::new(inst_set, ptr, Type::I256), Type::I256))
                    };
                }
                let word_len = self.fb.make_imm_value(Immediate::from_i256(
                    I256::from(32u64),
                    self.fb.type_of(len),
                ));
                let partial = self.fb.append_block();
                let done = self.fb.append_block();
                let incoming = if self.module.is_native_target() {
                    // Native reads stop at `len` bytes, copied over a zeroed
                    // word.
                    let full = self.fb.append_block();
                    let copy = self.fb.append_block();
                    let short = self
                        .fb
                        .insert_inst(Lt::new(inst_set, len, word_len), Type::I1);
                    self.fb
                        .insert_inst_no_result(Br::new(inst_set, short, partial, full));
                    self.fb.switch_to_block(full);
                    let word = self
                        .fb
                        .insert_inst(Mload::new(inst_set, ptr, Type::I256), Type::I256);
                    let word = self.fb.insert_inst(Bswap::new(inst_set, word), Type::I256);
                    self.fb.insert_inst_no_result(Jump::new(inst_set, done));
                    // An empty read does not access `ptr`, which may be null.
                    self.fb.switch_to_block(partial);
                    let empty = self.fb.insert_inst(IsZero::new(inst_set, len), Type::I1);
                    self.fb
                        .insert_inst_no_result(Br::new(inst_set, empty, done, copy));
                    self.fb.switch_to_block(copy);
                    let scratch_ty = self.fb.ptr_type(Type::I256);
                    let scratch = self
                        .fb
                        .insert_inst(Alloca::new(inst_set, Type::I256), scratch_ty);
                    let zero = self.fb.make_imm_value(I256::zero());
                    self.fb
                        .insert_inst_no_result(Mstore::new(inst_set, scratch, zero, Type::I256));
                    self.fb.insert_inst_no_result(Memcopy::new(
                        self.module.required_inst::<Memcopy>()?,
                        scratch,
                        ptr,
                        len,
                    ));
                    let copied = self
                        .fb
                        .insert_inst(Mload::new(inst_set, scratch, Type::I256), Type::I256);
                    let copied = self
                        .fb
                        .insert_inst(Bswap::new(inst_set, copied), Type::I256);
                    self.fb.insert_inst_no_result(Jump::new(inst_set, done));
                    smallvec![(word, full), (zero, partial), (copied, copy)]
                } else {
                    // On EVM, read only `len` bytes when `len < 32` via
                    // `evm_mload_bytes` so short/empty reads never touch bytes
                    // past `ptr + len`, then left-align into the high bytes.
                    let full = self.fb.append_block();
                    let short = self
                        .fb
                        .insert_inst(Lt::new(inst_set, len, word_len), Type::I1);
                    self.fb
                        .insert_inst_no_result(Br::new(inst_set, short, partial, full));
                    self.fb.switch_to_block(full);
                    let word = self
                        .fb
                        .insert_inst(Mload::new(inst_set, ptr, Type::I256), Type::I256);
                    self.fb.insert_inst_no_result(Jump::new(inst_set, done));
                    self.fb.switch_to_block(partial);
                    let aligned = self.read_short_word(ptr, len)?;
                    self.fb.insert_inst_no_result(Jump::new(inst_set, done));
                    smallvec![(word, full), (aligned, partial)]
                };
                self.fb.switch_to_block(done);
                self.fb
                    .insert_inst(Phi::new(inst_set, incoming), Type::I256)
            }
            RuntimeBuiltin::Msize => self.fb.insert_inst(
                EvmMsize::new(self.module.required_inst::<EvmMsize>()?),
                Type::I256,
            ),
            RuntimeBuiltin::Sload { slot } => {
                let slot = self.local_value(*slot)?;
                self.fb.insert_inst(
                    EvmSload::new(self.module.required_inst::<EvmSload>()?, slot),
                    Type::I256,
                )
            }
            RuntimeBuiltin::Sstore { slot, value } => {
                let slot = self.local_value(*slot)?;
                let value = self.local_value(*value)?;
                self.fb.insert_inst_no_result(EvmSstore::new(
                    self.module.required_inst::<EvmSstore>()?,
                    slot,
                    value,
                ));
                zero_for_type(&mut self.fb, Type::Unit)
            }
            RuntimeBuiltin::ZeroState { space, slot, len } => {
                let inst_set = self.module.inst_set();
                let slot = self.local_value(*slot)?;
                let len = self.local_value(*len)?;
                // The slots wrap around the slot space like the stores of an
                // unrolled clear, so the loop stops at `slot + len` exactly.
                let end = self
                    .fb
                    .insert_inst(Add::new(inst_set, slot, len), Type::I256);
                let entry = self
                    .fb
                    .current_block()
                    .expect("a state clear requires a block");
                let header = self.fb.append_block();
                let body = self.fb.append_block();
                let done = self.fb.append_block();
                self.fb.insert_inst_no_result(Jump::new(inst_set, header));
                self.fb.switch_to_block(header);
                let at = self
                    .fb
                    .insert_inst(Phi::new(inst_set, smallvec![(slot, entry)]), Type::I256);
                let more = self.fb.insert_inst(Ne::new(inst_set, at, end), Type::I1);
                self.fb
                    .insert_inst_no_result(Br::new(inst_set, more, body, done));
                self.fb.switch_to_block(body);
                let zero = self.fb.make_imm_value(I256::zero());
                self.store_word(at, *space, zero)?;
                let one = self.fb.make_imm_value(I256::one());
                let next = self.fb.insert_inst(Add::new(inst_set, at, one), Type::I256);
                self.fb.append_phi_arg(at, next, body);
                self.fb.insert_inst_no_result(Jump::new(inst_set, header));
                self.fb.switch_to_block(done);
                zero_for_type(&mut self.fb, Type::Unit)
            }
            RuntimeBuiltin::CallValue => self.fb.insert_inst(
                EvmCallValue::new(self.module.required_inst::<EvmCallValue>()?),
                Type::I256,
            ),
            RuntimeBuiltin::ReturnDataSize => self.fb.insert_inst(
                EvmReturnDataSize::new(self.module.required_inst::<EvmReturnDataSize>()?),
                Type::I256,
            ),
            RuntimeBuiltin::CallDataSize => self.fb.insert_inst(
                EvmCalldataSize::new(self.module.required_inst::<EvmCalldataSize>()?),
                Type::I256,
            ),
            RuntimeBuiltin::CallDataLoad { offset } => {
                let offset = self.local_value(*offset)?;
                self.fb.insert_inst(
                    EvmCalldataLoad::new(self.module.required_inst::<EvmCalldataLoad>()?, offset),
                    Type::I256,
                )
            }
            RuntimeBuiltin::ReturnDataCopy { dst, offset, len } => {
                let dst = self.local_value(*dst)?;
                let offset = self.local_value(*offset)?;
                let len = self.local_value(*len)?;
                self.fb.insert_inst_no_result(EvmReturnDataCopy::new(
                    self.module.required_inst::<EvmReturnDataCopy>()?,
                    dst,
                    offset,
                    len,
                ));
                zero_for_type(&mut self.fb, Type::Unit)
            }
            RuntimeBuiltin::CallDataCopy { dst, offset, len } => {
                let dst = self.local_value(*dst)?;
                let offset = self.local_value(*offset)?;
                let len = self.local_value(*len)?;
                self.fb.insert_inst_no_result(EvmCalldataCopy::new(
                    self.module.required_inst::<EvmCalldataCopy>()?,
                    dst,
                    offset,
                    len,
                ));
                zero_for_type(&mut self.fb, Type::Unit)
            }
            RuntimeBuiltin::CodeSize => self.fb.insert_inst(
                EvmCodeSize::new(self.module.required_inst::<EvmCodeSize>()?),
                Type::I256,
            ),
            RuntimeBuiltin::CodeCopy { dst, offset, len } => {
                let dst = self.local_value(*dst)?;
                let offset = self.local_value(*offset)?;
                let len = self.local_value(*len)?;
                self.fb.insert_inst_no_result(EvmCodeCopy::new(
                    self.module.required_inst::<EvmCodeCopy>()?,
                    dst,
                    offset,
                    len,
                ));
                zero_for_type(&mut self.fb, Type::Unit)
            }
            RuntimeBuiltin::ExtCodeSize { addr } => {
                let addr = self.local_value(*addr)?;
                self.fb.insert_inst(
                    EvmExtCodeSize::new(self.module.required_inst::<EvmExtCodeSize>()?, addr),
                    Type::I256,
                )
            }
            RuntimeBuiltin::ExtCodeCopy {
                addr,
                dst,
                offset,
                len,
            } => {
                let addr = self.local_value(*addr)?;
                let dst = self.local_value(*dst)?;
                let offset = self.local_value(*offset)?;
                let len = self.local_value(*len)?;
                self.fb.insert_inst_no_result(EvmExtCodeCopy::new(
                    self.module.required_inst::<EvmExtCodeCopy>()?,
                    addr,
                    dst,
                    offset,
                    len,
                ));
                zero_for_type(&mut self.fb, Type::Unit)
            }
            RuntimeBuiltin::ExtCodeHash { addr } => {
                let addr = self.local_value(*addr)?;
                self.fb.insert_inst(
                    EvmExtCodeHash::new(self.module.required_inst::<EvmExtCodeHash>()?, addr),
                    Type::I256,
                )
            }
            RuntimeBuiltin::Keccak256 { offset, len } => {
                let offset = self.local_value(*offset)?;
                let len = self.local_value(*len)?;
                self.fb.insert_inst(
                    EvmKeccak256::new(self.module.required_inst::<EvmKeccak256>()?, offset, len),
                    Type::I256,
                )
            }
            RuntimeBuiltin::KeccakWords { words } => {
                let words = words
                    .iter()
                    .map(|word| self.local_value(*word))
                    .collect::<Result<_, _>>()?;
                self.fb.insert_inst(
                    EvmKeccak256Words::new(
                        self.module.required_inst::<EvmKeccak256Words>()?,
                        words,
                    ),
                    Type::I256,
                )
            }
            RuntimeBuiltin::Sha256Compress { state, block } => {
                let ty = self.local_ty(*state)?;
                let state = self.local_value(*state)?;
                let block = self.local_value(*block)?;
                self.fb.insert_inst(
                    Sha256Compress::new(
                        self.module.required_inst::<Sha256Compress>()?,
                        state,
                        block,
                    ),
                    ty,
                )
            }
            RuntimeBuiltin::AddMod { lhs, rhs, modulus } => {
                let lhs = self.local_value(*lhs)?;
                let rhs = self.local_value(*rhs)?;
                let modulus = self.local_value(*modulus)?;
                self.fb.insert_inst(
                    EvmAddMod::new(self.module.required_inst::<EvmAddMod>()?, lhs, rhs, modulus),
                    Type::I256,
                )
            }
            RuntimeBuiltin::MulMod { lhs, rhs, modulus } => {
                let lhs = self.local_value(*lhs)?;
                let rhs = self.local_value(*rhs)?;
                let modulus = self.local_value(*modulus)?;
                self.fb.insert_inst(
                    EvmMulMod::new(self.module.required_inst::<EvmMulMod>()?, lhs, rhs, modulus),
                    Type::I256,
                )
            }
            RuntimeBuiltin::LeadingZeros { value } => {
                let value = self.local_value(*value)?;
                let ty = self.fb.type_of(value);
                self.fb
                    .insert_inst(Clz::new(self.module.inst_set(), value), ty)
            }
            RuntimeBuiltin::TrailingZeros { value } => {
                let value = self.local_value(*value)?;
                let ty = self.fb.type_of(value);
                self.fb
                    .insert_inst(Ctz::new(self.module.inst_set(), value), ty)
            }
            RuntimeBuiltin::SwapBytes { value } => {
                let value = self.local_value(*value)?;
                let ty = self.fb.type_of(value);
                self.fb
                    .insert_inst(Bswap::new(self.module.inst_set(), value), ty)
            }
            RuntimeBuiltin::BlackBox { value } => {
                let value = self.local_value(*value)?;
                let ty = self.fb.type_of(value);
                self.fb.insert_inst(
                    BlackBox::new(self.module.required_inst::<BlackBox>()?, value),
                    ty,
                )
            }
            RuntimeBuiltin::Byte { pos, value } => {
                let pos = self.local_value(*pos)?;
                let value = self.local_value(*value)?;
                if self.module.is_native_target() {
                    self.lower_byte(pos, value)
                } else {
                    self.fb.insert_inst(
                        EvmByte::new(self.module.required_inst::<EvmByte>()?, pos, value),
                        Type::I256,
                    )
                }
            }
            RuntimeBuiltin::SignExtend { byte, value } => {
                let byte = self.local_value(*byte)?;
                let value = self.local_value(*value)?;
                if self.module.is_native_target() {
                    self.lower_sign_extend(byte, value)
                } else {
                    self.fb.insert_inst(
                        EvmSignExtend::new(
                            self.module.required_inst::<EvmSignExtend>()?,
                            byte,
                            value,
                        ),
                        Type::I256,
                    )
                }
            }
            RuntimeBuiltin::IntrinsicArith {
                op,
                checked,
                lhs,
                rhs,
                class,
            } => {
                let ty = scalar_ty(class);
                let lhs = self.local_value(*lhs)?;
                let rhs = self.local_value(*rhs)?;
                let lhs = self.cast_scalar(lhs, ty)?;
                let rhs = self.cast_scalar(rhs, ty)?;
                let signed = matches!(class.repr, ScalarRepr::Int { signed: true, .. });
                self.lower_arith(intrinsic_arith_binop(*op), *checked, lhs, rhs, ty, signed)?
            }
            RuntimeBuiltin::Saturating {
                op,
                lhs,
                rhs,
                class,
            } => {
                let lhs = self.local_value(*lhs)?;
                let rhs = self.local_value(*rhs)?;
                let lhs = self.cast_scalar(lhs, scalar_ty(class))?;
                let rhs = self.cast_scalar(rhs, scalar_ty(class))?;
                let signed = class.is_signed_int();
                match (op, signed) {
                    (OverflowBinOp::Add, true) => self.fb.insert_saddsat(lhs, rhs),
                    (OverflowBinOp::Add, false) => self.fb.insert_uaddsat(lhs, rhs),
                    (OverflowBinOp::Sub, true) => self.fb.insert_ssubsat(lhs, rhs),
                    (OverflowBinOp::Sub, false) => self.fb.insert_usubsat(lhs, rhs),
                    (OverflowBinOp::Mul, true) => self.fb.insert_smulsat(lhs, rhs),
                    (OverflowBinOp::Mul, false) => self.fb.insert_umulsat(lhs, rhs),
                }
            }
            RuntimeBuiltin::Overflowing {
                op,
                lhs,
                rhs,
                class,
                layout,
            } => {
                let lhs = self.local_value(*lhs)?;
                let rhs = self.local_value(*rhs)?;
                let lhs = self.cast_scalar(lhs, scalar_ty(class))?;
                let rhs = self.cast_scalar(rhs, scalar_ty(class))?;
                let [value, overflow] = match (op, class.is_signed_int()) {
                    (OverflowBinOp::Add, true) => self.fb.insert_saddo(lhs, rhs),
                    (OverflowBinOp::Add, false) => self.fb.insert_uaddo(lhs, rhs),
                    (OverflowBinOp::Sub, true) => self.fb.insert_ssubo(lhs, rhs),
                    (OverflowBinOp::Sub, false) => self.fb.insert_usubo(lhs, rhs),
                    (OverflowBinOp::Mul, true) => self.fb.insert_smulo(lhs, rhs),
                    (OverflowBinOp::Mul, false) => self.fb.insert_umulo(lhs, rhs),
                };
                let ty = self.module.ty_for_layout(*layout)?;
                self.fb.insert_inst(
                    AggMake::new(self.module.inst_set(), ty, smallvec![value, overflow]),
                    ty,
                )
            }
            RuntimeBuiltin::Address => self.fb.insert_inst(
                EvmAddress::new(self.module.required_inst::<EvmAddress>()?),
                Type::I256,
            ),
            RuntimeBuiltin::Caller => self.fb.insert_inst(
                EvmCaller::new(self.module.required_inst::<EvmCaller>()?),
                Type::I256,
            ),
            RuntimeBuiltin::Origin => self.fb.insert_inst(
                EvmOrigin::new(self.module.required_inst::<EvmOrigin>()?),
                Type::I256,
            ),
            RuntimeBuiltin::GasPrice => self.fb.insert_inst(
                EvmGasPrice::new(self.module.required_inst::<EvmGasPrice>()?),
                Type::I256,
            ),
            RuntimeBuiltin::CoinBase => self.fb.insert_inst(
                EvmCoinBase::new(self.module.required_inst::<EvmCoinBase>()?),
                Type::I256,
            ),
            RuntimeBuiltin::Balance { addr } => {
                let addr = self.local_value(*addr)?;
                self.fb.insert_inst(
                    EvmBalance::new(self.module.required_inst::<EvmBalance>()?, addr),
                    Type::I256,
                )
            }
            RuntimeBuiltin::Timestamp => self.fb.insert_inst(
                EvmTimestamp::new(self.module.required_inst::<EvmTimestamp>()?),
                Type::I256,
            ),
            RuntimeBuiltin::Number => self.fb.insert_inst(
                EvmNumber::new(self.module.required_inst::<EvmNumber>()?),
                Type::I256,
            ),
            RuntimeBuiltin::PrevRandao => self.fb.insert_inst(
                EvmPrevRandao::new(self.module.required_inst::<EvmPrevRandao>()?),
                Type::I256,
            ),
            RuntimeBuiltin::GasLimit => self.fb.insert_inst(
                EvmGasLimit::new(self.module.required_inst::<EvmGasLimit>()?),
                Type::I256,
            ),
            RuntimeBuiltin::ChainId => self.fb.insert_inst(
                EvmChainId::new(self.module.required_inst::<EvmChainId>()?),
                Type::I256,
            ),
            RuntimeBuiltin::BaseFee => self.fb.insert_inst(
                EvmBaseFee::new(self.module.required_inst::<EvmBaseFee>()?),
                Type::I256,
            ),
            RuntimeBuiltin::SelfBalance => self.fb.insert_inst(
                EvmSelfBalance::new(self.module.required_inst::<EvmSelfBalance>()?),
                Type::I256,
            ),
            RuntimeBuiltin::BlockHash { block } => {
                let block = self.local_value(*block)?;
                self.fb.insert_inst(
                    EvmBlockHash::new(self.module.required_inst::<EvmBlockHash>()?, block),
                    Type::I256,
                )
            }
            RuntimeBuiltin::BlobHash { index } => {
                let index = self.local_value(*index)?;
                self.fb.insert_inst(
                    EvmBlobHash::new(self.module.required_inst::<EvmBlobHash>()?, index),
                    Type::I256,
                )
            }
            RuntimeBuiltin::BlobBaseFee => self.fb.insert_inst(
                EvmBlobBaseFee::new(self.module.required_inst::<EvmBlobBaseFee>()?),
                Type::I256,
            ),
            RuntimeBuiltin::Gas => self.fb.insert_inst(
                EvmGas::new(self.module.required_inst::<EvmGas>()?),
                Type::I256,
            ),
            RuntimeBuiltin::CurrentCodeRegionLen => self.fb.insert_inst(
                SymSize::new(self.module.inst_set(), SymbolRef::CurrentSection),
                Type::I256,
            ),
            RuntimeBuiltin::CodeRegionOffset { region } => {
                let symbol = self.code_region_symbol_ref(*region);
                self.fb
                    .insert_inst(SymAddr::new(self.module.inst_set(), symbol), Type::I256)
            }
            RuntimeBuiltin::CodeRegionLen { region } => {
                let symbol = self.code_region_symbol_ref(*region);
                self.fb
                    .insert_inst(SymSize::new(self.module.inst_set(), symbol), Type::I256)
            }
            RuntimeBuiltin::Malloc { size } | RuntimeBuiltin::TryMalloc { size } => {
                let size = self.local_value(*size)?;
                let pointer = self.fb.ptr_type(Type::I8);
                if self.module.is_native_target() {
                    let func = if matches!(builtin, RuntimeBuiltin::TryMalloc { .. }) {
                        NativeRuntimeFunc::TryAlloc
                    } else {
                        NativeRuntimeFunc::Alloc
                    };
                    let address = self
                        .call_native_runtime(func, &[size])?
                        .expect("an allocation returns its address");
                    self.coerce_value_to_ty(address, pointer)?
                } else {
                    // EVM memory runs out only with the gas, so no allocation
                    // fails with a result.
                    self.fb.insert_inst(
                        EvmMalloc::new(self.module.required_inst::<EvmMalloc>()?, size),
                        pointer,
                    )
                }
            }
            RuntimeBuiltin::Free { ptr } => {
                // EVM memory is never reclaimed.
                if self.module.is_native_target() {
                    let ptr = self.local_value(*ptr)?;
                    self.call_native_runtime(NativeRuntimeFunc::Dealloc, &[ptr])?;
                }
                zero_for_type(&mut self.fb, Type::Unit)
            }
            RuntimeBuiltin::Realloc { ptr, used, size }
            | RuntimeBuiltin::TryRealloc { ptr, used, size } => {
                let ptr = self.local_value(*ptr)?;
                let used = self.local_value(*used)?;
                let size = self.local_value(*size)?;
                let pointer = self.fb.ptr_type(Type::I8);
                if self.module.is_native_target() {
                    let func = if matches!(builtin, RuntimeBuiltin::TryRealloc { .. }) {
                        NativeRuntimeFunc::TryRealloc
                    } else {
                        NativeRuntimeFunc::Realloc
                    };
                    let address = self
                        .call_native_runtime(func, &[ptr, used, size])?
                        .expect("a resize returns its address");
                    self.coerce_value_to_ty(address, pointer)?
                } else {
                    // EVM memory runs out only with the gas and is never
                    // reclaimed, so a resize is a fresh allocation and a copy.
                    let address = self.fb.insert_inst(
                        EvmMalloc::new(self.module.required_inst::<EvmMalloc>()?, size),
                        pointer,
                    );
                    self.fb.insert_inst_no_result(EvmMcopy::new(
                        self.module.required_inst::<EvmMcopy>()?,
                        address,
                        ptr,
                        used,
                    ));
                    address
                }
            }
            RuntimeBuiltin::PtrOffsetBytes { ptr, offset } => {
                let ptr = self.local_value(*ptr)?;
                let offset = self.local_value(*offset)?;
                self.offset_address(ptr, offset)?
            }
            RuntimeBuiltin::BytesPtr { value, mutable } => {
                let name = if *mutable {
                    "bytes_mut_ptr"
                } else {
                    "bytes_ptr"
                };
                if !self.module.is_native_target() {
                    return Err(LowerError::Unsupported(format!(
                        "core::ptr::{name} is only supported on native and wasm targets"
                    )));
                }
                let class = self.body.value_class(*value).cloned().ok_or_else(|| {
                    LowerError::Internal(format!("{name} requires a source runtime class"))
                })?;
                let val = self.local_value(*value)?;
                let mem_addr_ty = self.module.address_ty(AddressSpace::Memory);
                match class {
                    RuntimeClass::Ref {
                        pointee,
                        kind:
                            RefKind::Object
                            | RefKind::Provider {
                                space: AddressSpace::Memory,
                                ..
                            },
                        ..
                    } => {
                        let pointee_ty = self.module.ty_for_class(&pointee)?;
                        self.materialize_object_stack_addr(val, pointee_ty, mem_addr_ty)?
                    }
                    RuntimeClass::Ref {
                        kind: RefKind::Native,
                        ..
                    } => {
                        let addr = self.load_memory_reference(val)?.addr;
                        self.coerce_value_to_ty(addr, mem_addr_ty)?
                    }
                    // A constant has no storage of its own to write: a read-only
                    // address is that of a fresh copy, and a mutable one would
                    // lose its writes, so the verifier rejects it.
                    RuntimeClass::Ref {
                        kind: RefKind::Const,
                        pointee,
                        ..
                    } if !*mutable => {
                        let (object, pointee_ty) = self.materialize_const_object(val, &pointee)?;
                        self.materialize_object_stack_addr(object, pointee_ty, mem_addr_ty)?
                    }
                    RuntimeClass::RawAddr {
                        space: AddressSpace::Memory,
                        ..
                    } => self.coerce_value_to_ty(val, mem_addr_ty)?,
                    other => {
                        return Err(LowerError::Internal(format!(
                            "{name} expected addressable memory byte-array storage, found {other:?}"
                        )));
                    }
                }
            }
            RuntimeBuiltin::Call {
                gas,
                addr,
                value,
                args_offset,
                args_len,
                ret_offset,
                ret_len,
            } => {
                let gas = self.local_value(*gas)?;
                let addr = self.local_value(*addr)?;
                let value = self.local_value(*value)?;
                let args_offset = self.local_value(*args_offset)?;
                let args_len = self.local_value(*args_len)?;
                let ret_offset = self.local_value(*ret_offset)?;
                let ret_len = self.local_value(*ret_len)?;
                self.fb.insert_inst(
                    EvmCall::new(
                        self.module.required_inst::<EvmCall>()?,
                        gas,
                        addr,
                        value,
                        args_offset,
                        args_len,
                        ret_offset,
                        ret_len,
                    ),
                    Type::I256,
                )
            }
            RuntimeBuiltin::StaticCall {
                gas,
                addr,
                args_offset,
                args_len,
                ret_offset,
                ret_len,
            } => {
                let gas = self.local_value(*gas)?;
                let addr = self.local_value(*addr)?;
                let args_offset = self.local_value(*args_offset)?;
                let args_len = self.local_value(*args_len)?;
                let ret_offset = self.local_value(*ret_offset)?;
                let ret_len = self.local_value(*ret_len)?;
                self.fb.insert_inst(
                    EvmStaticCall::new(
                        self.module.required_inst::<EvmStaticCall>()?,
                        gas,
                        addr,
                        args_offset,
                        args_len,
                        ret_offset,
                        ret_len,
                    ),
                    Type::I256,
                )
            }
            RuntimeBuiltin::DelegateCall {
                gas,
                addr,
                args_offset,
                args_len,
                ret_offset,
                ret_len,
            } => {
                let gas = self.local_value(*gas)?;
                let addr = self.local_value(*addr)?;
                let args_offset = self.local_value(*args_offset)?;
                let args_len = self.local_value(*args_len)?;
                let ret_offset = self.local_value(*ret_offset)?;
                let ret_len = self.local_value(*ret_len)?;
                self.fb.insert_inst(
                    EvmDelegateCall::new(
                        self.module.required_inst::<EvmDelegateCall>()?,
                        gas,
                        addr,
                        args_offset,
                        args_len,
                        ret_offset,
                        ret_len,
                    ),
                    Type::I256,
                )
            }
            RuntimeBuiltin::Create { value, offset, len } => {
                let value = self.local_value(*value)?;
                let offset = self.local_value(*offset)?;
                let len = self.local_value(*len)?;
                self.fb.insert_inst(
                    EvmCreate::new(
                        self.module.required_inst::<EvmCreate>()?,
                        value,
                        offset,
                        len,
                    ),
                    Type::I256,
                )
            }
            RuntimeBuiltin::Create2 {
                value,
                offset,
                len,
                salt,
            } => {
                let value = self.local_value(*value)?;
                let offset = self.local_value(*offset)?;
                let len = self.local_value(*len)?;
                let salt = self.local_value(*salt)?;
                self.fb.insert_inst(
                    EvmCreate2::new(
                        self.module.required_inst::<EvmCreate2>()?,
                        value,
                        offset,
                        len,
                        salt,
                    ),
                    Type::I256,
                )
            }
            RuntimeBuiltin::Log0 { offset, len } => {
                let offset = self.local_value(*offset)?;
                let len = self.local_value(*len)?;
                self.fb.insert_inst_no_result(EvmLog0::new(
                    self.module.required_inst::<EvmLog0>()?,
                    offset,
                    len,
                ));
                zero_for_type(&mut self.fb, Type::Unit)
            }
            RuntimeBuiltin::Log1 {
                offset,
                len,
                topic0,
            } => {
                let offset = self.local_value(*offset)?;
                let len = self.local_value(*len)?;
                let topic0 = self.local_value(*topic0)?;
                self.fb.insert_inst_no_result(EvmLog1::new(
                    self.module.required_inst::<EvmLog1>()?,
                    offset,
                    len,
                    topic0,
                ));
                zero_for_type(&mut self.fb, Type::Unit)
            }
            RuntimeBuiltin::Log2 {
                offset,
                len,
                topic0,
                topic1,
            } => {
                let offset = self.local_value(*offset)?;
                let len = self.local_value(*len)?;
                let topic0 = self.local_value(*topic0)?;
                let topic1 = self.local_value(*topic1)?;
                self.fb.insert_inst_no_result(EvmLog2::new(
                    self.module.required_inst::<EvmLog2>()?,
                    offset,
                    len,
                    topic0,
                    topic1,
                ));
                zero_for_type(&mut self.fb, Type::Unit)
            }
            RuntimeBuiltin::Log3 {
                offset,
                len,
                topic0,
                topic1,
                topic2,
            } => {
                let offset = self.local_value(*offset)?;
                let len = self.local_value(*len)?;
                let topic0 = self.local_value(*topic0)?;
                let topic1 = self.local_value(*topic1)?;
                let topic2 = self.local_value(*topic2)?;
                self.fb.insert_inst_no_result(EvmLog3::new(
                    self.module.required_inst::<EvmLog3>()?,
                    offset,
                    len,
                    topic0,
                    topic1,
                    topic2,
                ));
                zero_for_type(&mut self.fb, Type::Unit)
            }
            RuntimeBuiltin::Log4 {
                offset,
                len,
                topic0,
                topic1,
                topic2,
                topic3,
            } => {
                let offset = self.local_value(*offset)?;
                let len = self.local_value(*len)?;
                let topic0 = self.local_value(*topic0)?;
                let topic1 = self.local_value(*topic1)?;
                let topic2 = self.local_value(*topic2)?;
                let topic3 = self.local_value(*topic3)?;
                self.fb.insert_inst_no_result(EvmLog4::new(
                    self.module.required_inst::<EvmLog4>()?,
                    offset,
                    len,
                    topic0,
                    topic1,
                    topic2,
                    topic3,
                ));
                zero_for_type(&mut self.fb, Type::Unit)
            }
            RuntimeBuiltin::CallDataSelector => {
                let zero = self.fb.make_imm_value(I256::zero());
                let word = self.fb.insert_inst(
                    EvmCalldataLoad::new(self.module.required_inst::<EvmCalldataLoad>()?, zero),
                    Type::I256,
                );
                let shift = self.fb.make_imm_value(I256::from(224u64));
                self.fb
                    .insert_inst(Shr::new(self.module.inst_set(), shift, word), Type::I256)
            }
            RuntimeBuiltin::MakeContractFieldRef { slot, class, .. } => {
                match class {
                    RuntimeClass::Ref {
                        pointee,
                        kind:
                            RefKind::Provider {
                                space: AddressSpace::Memory,
                                ..
                            },
                        ..
                    } => {
                        // Init-time immutable contract fields are represented as memory-backed
                        // providers, which lower to object references in Sonatina. Allocate a
                        // fresh object for the field and let the init wrapper serialize its
                        // final contents into the returned runtime bytecode.
                        let pointee_ty = self.module.ty_for_class(pointee)?;
                        let objref_ty = self.fb.module_builder.objref_type(pointee_ty);
                        self.fb.insert_inst(
                            ObjAlloc::new(self.module.inst_set(), pointee_ty),
                            objref_ty,
                        )
                    }
                    RuntimeClass::Ref {
                        kind:
                            RefKind::Provider {
                                space: AddressSpace::Code,
                                ..
                            },
                        ..
                    } => {
                        // Code-backed contract fields are stored in a tail data section appended
                        // to the deployed runtime bytecode, so the runtime absolute offset is
                        // `codesize + slot`.
                        let mir::ContractFieldSlot::CodeTailBytes(tail_offset) = slot else {
                            return Err(LowerError::Internal(format!(
                                "code-backed contract field ref should carry a code-tail slot, got {slot}"
                            )));
                        };
                        let code_size = self.fb.insert_inst(
                            EvmCodeSize::new(self.module.required_inst::<EvmCodeSize>()?),
                            Type::I256,
                        );
                        let offset = self.fb.make_imm_value(I256::from(*tail_offset));
                        self.fb.insert_inst(
                            Add::new(self.module.inst_set(), code_size, offset),
                            Type::I256,
                        )
                    }
                    _ => {
                        let mir::ContractFieldSlot::Words(words) = slot else {
                            return Err(LowerError::Internal(format!(
                                "contract field ref should carry a word slot, got {slot}"
                            )));
                        };
                        self.fb
                            .make_imm_value(I256::from_be_bytes(&words.to_be_bytes::<32>()))
                    }
                }
            }
        })
    }

    fn code_region_symbol_ref(&self, region: mir::RuntimeCodeRegion<'db>) -> SymbolRef {
        if let Some(symbol) = self.module.external_code_symbol(region) {
            return symbol;
        }
        if !self.current_sections.is_empty()
            && self
                .module
                .package
                .code_regions(self.module.db)
                .iter()
                .find(|resolved| resolved.region(self.module.db) == region)
                .is_some_and(|resolved| {
                    self.current_sections.iter().all(|current_section| {
                        runtime_section_refs_match(resolved.source(self.module.db), current_section)
                    })
                })
        {
            SymbolRef::CurrentSection
        } else {
            SymbolRef::Embed(EmbedSymbol::from(code_region_symbol(
                self.module.db,
                self.module.package,
                region,
            )))
        }
    }

    fn lower_terminator(
        &mut self,
        terminator: &RTerminator<'db>,
        constant_revert: Option<&[u8]>,
    ) -> Result<(), LowerError> {
        match terminator {
            RTerminator::Yield { .. } => {
                return Err(LowerError::Internal(
                    "projections are inlined before code generation".into(),
                ));
            }
            RTerminator::Goto(block) => {
                self.fb.insert_inst_no_result(Jump::new(
                    self.module.inst_set(),
                    self.block_id(*block)?,
                ));
            }
            RTerminator::Branch {
                cond,
                then_bb,
                else_bb,
            } => {
                let cond = self.local_value(*cond)?;
                let cond = condition_to_i1(&mut self.fb, cond, self.module.inst_set());
                self.fb.insert_inst_no_result(Br::new(
                    self.module.inst_set(),
                    cond,
                    self.block_id(*then_bb)?,
                    self.block_id(*else_bb)?,
                ));
            }
            RTerminator::SwitchScalar {
                discr,
                cases,
                default,
            } => {
                let discr = self.local_value(*discr)?;
                let table = cases
                    .iter()
                    .map(|(value, block)| {
                        Ok((
                            self.fb
                                .make_imm_value(self.module.immediate_for_const(value, None)?),
                            self.block_id(*block)?,
                        ))
                    })
                    .collect::<Result<Vec<_>, LowerError>>()?;
                self.fb.insert_inst_no_result(BrTable::new(
                    self.module.inst_set(),
                    discr,
                    Some(self.block_id(*default)?),
                    table,
                ));
            }
            RTerminator::MatchEnumTag { cases, default, .. } => {
                let (tag, enum_layout) = match terminator {
                    RTerminator::MatchEnumTag {
                        tag, enum_layout, ..
                    } => (self.local_value(*tag)?, *enum_layout),
                    _ => unreachable!(),
                };
                let table = cases
                    .iter()
                    .map(|(variant, block)| {
                        Ok((
                            self.fb.make_imm_value(
                                self.module.enum_tag_immediate(enum_layout, variant.index)?,
                            ),
                            self.block_id(*block)?,
                        ))
                    })
                    .collect::<Result<Vec<_>, LowerError>>()?;
                if table.is_empty() && default.is_none() {
                    return Err(LowerError::Internal(
                        "cannot lower MatchEnumTag with no cases and no default".to_string(),
                    ));
                }
                self.fb.insert_inst_no_result(BrTable::new(
                    self.module.inst_set(),
                    tag,
                    default.map(|block| self.block_id(block)).transpose()?,
                    table,
                ));
            }
            RTerminator::TerminalCall { callee, args } => {
                let args = self.lower_call_args(*callee, args)?;
                let call = Call::new(self.module.inst_set(), self.module.func_ref(*callee)?, args);
                // A diverging callee may still declare a return value; the call
                // must match its signature even though the result is unused.
                match &callee.interface_signature(self.module.db).ret {
                    Some(class) => {
                        let ret_ty = self.module.ty_for_class(class)?;
                        self.fb.insert_inst(call, ret_ty);
                    }
                    None => {
                        self.fb.insert_inst_no_result(call);
                    }
                }
                self.fb
                    .insert_inst_no_result(Unreachable::new(self.module.inst_set()));
            }
            RTerminator::ReturnData { offset, len } => {
                let offset = self.local_value(*offset)?;
                let len = self.local_value(*len)?;
                self.fb.insert_inst_no_result(EvmReturn::new(
                    self.module.required_inst::<EvmReturn>()?,
                    offset,
                    len,
                ));
            }
            RTerminator::ReturnCode { offset, len } => {
                let offset = self.local_value(*offset)?;
                let len = self.local_value(*len)?;
                self.fb.insert_inst_no_result(EvmReturnCode::new(
                    self.module.required_inst::<EvmReturnCode>()?,
                    offset,
                    len,
                ));
            }
            RTerminator::Revert { offset, len } => {
                if self.module.traps_on_panic() {
                    // The statements that compute the data are not lowered.
                    self.insert_native_panic(NativePanic::Revert, &[])?;
                } else if self.module.is_native_target() {
                    let (data_ptr, data_len) = if let Some(payload) = constant_revert {
                        let gv = self.module.const_bytes_global(payload);
                        let ptr = self.fb.insert_inst(
                            SymAddr::new(self.module.inst_set(), SymbolRef::Global(gv)),
                            self.fb.module_builder.ctx.type_layout.pointer_repl(),
                        );
                        let len = self.fb.make_imm_value(payload.len() as i64);
                        (ptr, len)
                    } else {
                        (self.local_value(*offset)?, self.local_value(*len)?)
                    };
                    if self.module.panics.reports_location() {
                        let loc = self.current_panic_location(false);
                        let [loc_ptr, loc_len] = self.panic_location_args(loc);
                        self.insert_native_panic(
                            NativePanic::Revert,
                            &[data_ptr, data_len, loc_ptr, loc_len],
                        )?;
                    } else {
                        self.insert_native_panic(NativePanic::Revert, &[data_ptr, data_len])?;
                    }
                } else {
                    let offset = self.local_value(*offset)?;
                    let len = self.local_value(*len)?;
                    self.fb.insert_inst_no_result(EvmRevert::new(
                        self.module.required_inst::<EvmRevert>()?,
                        offset,
                        len,
                    ));
                }
            }
            RTerminator::RevertEmpty => {
                let loc = self.current_panic_location(false);
                self.insert_empty_revert_at(loc)?;
            }
            RTerminator::Panic { code } => {
                let code = self.local_value(*code)?;
                let loc = self.current_panic_location(false);
                self.insert_panic_revert_at(code, loc)?;
            }
            RTerminator::SelfDestruct { beneficiary } => {
                let beneficiary = self.local_value(*beneficiary)?;
                self.fb.insert_inst_no_result(EvmSelfDestruct::new(
                    self.module.required_inst::<EvmSelfDestruct>()?,
                    beneficiary,
                ));
            }
            RTerminator::Trap(kind) => {
                if self.module.is_native_target() {
                    let kind_code = self.fb.make_imm_value(trap_kind_code(*kind) as i8);
                    let loc = self.current_panic_location(true);
                    let [loc_ptr, loc_len] = self.panic_location_args(loc);
                    self.insert_native_panic(NativePanic::Trap, &[kind_code, loc_ptr, loc_len])?;
                } else {
                    self.fb.insert_inst_no_result(EvmInvalid::new(
                        self.module.required_inst::<EvmInvalid>()?,
                    ));
                }
            }
            RTerminator::Return(value) => match value {
                Some(value) => {
                    let value = self.local_value(*value)?;
                    self.fb
                        .insert_inst_no_result(Return::new_single(self.module.inst_set(), value))
                }
                None => self
                    .fb
                    .insert_inst_no_result(Return::new_unit(self.module.inst_set())),
            },
            RTerminator::Stop => {
                // Completing a compiler-generated test root returns to the native
                // harness. Explicit EVM STOP instructions remain target-specific.
                if self.module.is_native_target()
                    && let RuntimeInstanceSource::Synthetic(synthetic) =
                        self.body.owner.key(self.module.db).source(self.module.db)
                    && matches!(
                        synthetic.spec(self.module.db),
                        RuntimeSyntheticSpec::TestRoot { .. }
                    )
                {
                    self.fb
                        .insert_inst_no_result(Return::new_unit(self.module.inst_set()));
                } else {
                    self.fb.insert_inst_no_result(EvmStop::new(
                        self.module.required_inst::<EvmStop>()?,
                    ));
                }
            }
        }
        Ok(())
    }

    fn assign_local(&mut self, local: RLocalId, value: ValueId) -> Result<(), LowerError> {
        if self.slot_roots.contains_key(&local) {
            self.store_whole_local(local, value)
        } else if let Some(&var) = self.vars.get(&local) {
            let var_ty = self
                .body
                .value_class(local)
                .map(|class| self.module.ty_for_class(class))
                .transpose()?
                .ok_or_else(|| {
                    LowerError::Internal(format!("missing runtime class for {local:?}"))
                })?;
            let value = self.coerce_value_to_ty(value, var_ty)?;
            self.fb.def_var(var, value);
            Ok(())
        } else {
            Ok(())
        }
    }

    fn store_whole_local(&mut self, local: RLocalId, value: ValueId) -> Result<(), LowerError> {
        match self.slot_roots.get(&local).copied() {
            Some(SlotRoot::Ptr(ptr, ty)) => {
                let class = self.body.value_class(local).cloned().ok_or_else(|| {
                    LowerError::Internal(format!("missing runtime class for {local:?}"))
                })?;
                match &class {
                    RuntimeClass::Scalar(_)
                    | RuntimeClass::RawAddr { .. }
                    | RuntimeClass::Ref {
                        kind:
                            RefKind::Provider {
                                space:
                                    AddressSpace::Storage
                                    | AddressSpace::Transient
                                    | AddressSpace::Calldata
                                    | AddressSpace::Code,
                                ..
                            },
                        ..
                    } => self.store_to_ptr(ptr, AddressSpace::Memory, &class, value)?,
                    RuntimeClass::Ref { .. } => {
                        let value = self.coerce_value_to_ty(value, ty)?;
                        self.fb.insert_inst_no_result(Mstore::new(
                            self.module.inst_set(),
                            ptr,
                            value,
                            ty,
                        ));
                    }
                    RuntimeClass::AggregateValue { .. } => unreachable!(),
                }
                Ok(())
            }
            Some(SlotRoot::Object(object, _)) => {
                let class = self.body.value_class(local).cloned().ok_or_else(|| {
                    LowerError::Internal(format!("missing runtime class for {local:?}"))
                })?;
                self.copy_source_into_object(
                    CopySource::Value {
                        value,
                        class: class.clone(),
                    },
                    &class,
                    object,
                )
            }
            None => Err(LowerError::Internal(format!(
                "missing slot root for {local:?}"
            ))),
        }
    }

    fn local_value(&mut self, local: RLocalId) -> Result<ValueId, LowerError> {
        if let Some(root) = self.slot_roots.get(&local) {
            let class = self.body.value_class(local).cloned().ok_or_else(|| {
                LowerError::Internal(format!("missing runtime class for {local:?}"))
            })?;
            return match root {
                SlotRoot::Ptr(ptr, ty) => match &class {
                    RuntimeClass::Scalar(_)
                    | RuntimeClass::RawAddr { .. }
                    | RuntimeClass::Ref {
                        kind:
                            RefKind::Provider {
                                space:
                                    AddressSpace::Storage
                                    | AddressSpace::Transient
                                    | AddressSpace::Calldata
                                    | AddressSpace::Code,
                                ..
                            },
                        ..
                    } => self.load_from_ptr(*ptr, AddressSpace::Memory, &class),
                    RuntimeClass::Ref { .. } => Ok(self
                        .fb
                        .insert_inst(Mload::new(self.module.inst_set(), *ptr, *ty), *ty)),
                    RuntimeClass::AggregateValue { .. } => unreachable!(),
                },
                SlotRoot::Object(object, ty) => Ok(self
                    .fb
                    .insert_inst(ObjLoad::new(self.module.inst_set(), *object), *ty)),
            };
        }
        let var = self
            .vars
            .get(&local)
            .copied()
            .ok_or_else(|| LowerError::Internal(format!("missing variable for {local:?}")))?;
        Ok(self.fb.use_var(var))
    }

    fn local_ty(&mut self, local: RLocalId) -> Result<Type, LowerError> {
        let class = self
            .body
            .value_class(local)
            .ok_or_else(|| LowerError::Internal(format!("erased local {local:?} has no type")))?;
        self.module.ty_for_class(class)
    }

    fn place_terminal_for_carrier(
        &mut self,
        value: RLocalId,
        carrier_class: RuntimeClass<'db>,
        class: RuntimeClass<'db>,
        allow_value_carrier: bool,
        root_kind: &str,
    ) -> Result<PlaceTerminal<'db>, LowerError> {
        match carrier_class {
            RuntimeClass::Ref {
                kind: RefKind::Const,
                ..
            } => Ok(PlaceTerminal::Const {
                value: self.local_value(value)?,
                class,
            }),
            RuntimeClass::Ref {
                kind: RefKind::Native,
                ..
            } => {
                let value = self.local_value(value)?;
                Ok(PlaceTerminal::Reference {
                    reference: self.load_memory_reference(value)?,
                    class,
                })
            }
            RuntimeClass::Ref {
                kind: RefKind::Object,
                ..
            }
            | RuntimeClass::Ref {
                kind:
                    RefKind::Provider {
                        space: AddressSpace::Memory,
                        ..
                    },
                ..
            } => Ok(PlaceTerminal::Object {
                value: self.local_value(value)?,
                class,
            }),
            RuntimeClass::Ref {
                kind: RefKind::Provider { space, .. },
                ..
            } => Ok(PlaceTerminal::Ptr {
                addr: self.local_value(value)?,
                space,
                class,
                lane: PackedLane::of_ref(&carrier_class),
            }),
            RuntimeClass::AggregateValue { .. } if allow_value_carrier => {
                Ok(PlaceTerminal::Object {
                    value: self.local_value(value)?,
                    class,
                })
            }
            RuntimeClass::RawAddr { space, .. } if allow_value_carrier => Ok(PlaceTerminal::Ptr {
                addr: self.local_value(value)?,
                space,
                class,
                lane: None,
            }),
            RuntimeClass::Scalar(_)
            | RuntimeClass::AggregateValue { .. }
            | RuntimeClass::RawAddr { .. } => Err(LowerError::Internal(format!(
                "{root_kind} root did not lower to a supported place carrier"
            ))),
        }
    }

    fn place_terminal_from_loaded_carrier(
        &mut self,
        value: ValueId,
        carrier_class: &RuntimeClass<'db>,
    ) -> Result<PlaceTerminal<'db>, LowerError> {
        match carrier_class {
            RuntimeClass::Ref {
                kind: RefKind::Const,
                pointee,
                ..
            } => {
                let RuntimeClass::AggregateValue { .. } = &**pointee else {
                    return Err(LowerError::Internal(
                        "const carrier follow requires aggregate pointee".to_string(),
                    ));
                };
                Ok(PlaceTerminal::Const {
                    value,
                    class: (**pointee).clone(),
                })
            }
            RuntimeClass::Ref {
                kind: RefKind::Native,
                pointee,
                ..
            } => Ok(PlaceTerminal::Reference {
                reference: self.load_memory_reference(value)?,
                class: (**pointee).clone(),
            }),
            RuntimeClass::Ref {
                kind: RefKind::Object,
                pointee,
                ..
            }
            | RuntimeClass::Ref {
                kind:
                    RefKind::Provider {
                        space: AddressSpace::Memory,
                        ..
                    },
                pointee,
                ..
            } => Ok(PlaceTerminal::Object {
                value,
                class: (**pointee).clone(),
            }),
            RuntimeClass::Ref {
                kind: RefKind::Provider { space, .. },
                pointee,
                ..
            } => Ok(PlaceTerminal::Ptr {
                addr: value,
                space: *space,
                class: (**pointee).clone(),
                lane: PackedLane::of_ref(carrier_class),
            }),
            RuntimeClass::RawAddr {
                space,
                pointee: Some(pointee),
            } => Ok(PlaceTerminal::Ptr {
                addr: value,
                space: *space,
                class: pointee.target(self.module.db).clone(),
                lane: None,
            }),
            RuntimeClass::RawAddr { pointee: None, .. } => Err(LowerError::Unsupported(
                "cannot continue projection through an opaque raw-address carrier".to_string(),
            )),
            RuntimeClass::Scalar(_) | RuntimeClass::AggregateValue { .. } => {
                Err(LowerError::Internal(
                    "attempted to follow a non-carrier projected field".to_string(),
                ))
            }
        }
    }

    fn load_terminal_value(
        &mut self,
        terminal: &PlaceTerminal<'db>,
        class: &RuntimeClass<'db>,
    ) -> Result<ValueId, LowerError> {
        match terminal {
            PlaceTerminal::Reference { reference, .. } => self.load_referent(*reference, class),
            PlaceTerminal::StackPtr { addr, .. } => {
                let ty = self.module.ty_for_class(class)?;
                Ok(self
                    .fb
                    .insert_inst(Mload::new(self.module.inst_set(), *addr, ty), ty))
            }
            PlaceTerminal::Object { value, .. } => Ok(self.fb.insert_inst(
                ObjLoad::new(self.module.inst_set(), *value),
                self.module.ty_for_class(class)?,
            )),
            PlaceTerminal::Const { value, .. } => Ok(self.fb.insert_inst(
                ConstLoad::new(self.module.inst_set(), *value),
                self.module.ty_for_class(class)?,
            )),
            PlaceTerminal::Ptr {
                addr, space, lane, ..
            } => self.load_from_ptr_lane(*addr, *space, *lane, class),
        }
    }

    fn resolve_place(
        &mut self,
        place: &RuntimePlace<'db>,
    ) -> Result<Lowered<PlaceTerminal<'db>>, LowerError> {
        Ok(match self.resolve_place_full(place)? {
            Lowered::Value((terminal, _)) => Lowered::Value(terminal),
            Lowered::Terminated => Lowered::Terminated,
        })
    }

    /// Resolve `place` once, yielding both its lowered terminal and the
    /// projected result class.
    fn resolve_place_full(
        &mut self,
        place: &RuntimePlace<'db>,
    ) -> Result<Lowered<(PlaceTerminal<'db>, RuntimeClass<'db>)>, LowerError> {
        let program = self.module.db as &dyn mir::MirDb;
        let resolved = resolve_runtime_place(self.module.db, &program, &self.body, place)
            .map_err(|err| LowerError::Internal(format!("invalid runtime place: {err:?}")))?;
        let result_class = resolved.result_class.clone();
        let mut terminal = match resolved.root_kind {
            ResolvedPlaceRootKind::Slot { local, class } => {
                match self.slot_roots.get(&local).ok_or_else(|| {
                    LowerError::Internal(format!("missing slot root for {local:?}"))
                })? {
                    SlotRoot::Ptr(ptr, _) => PlaceTerminal::StackPtr { addr: *ptr, class },
                    SlotRoot::Object(value, _) => PlaceTerminal::Object {
                        value: *value,
                        class,
                    },
                }
            }
            ResolvedPlaceRootKind::Ref { value, class } => self.place_terminal_for_carrier(
                value,
                self.body
                    .value_class(value)
                    .cloned()
                    .ok_or_else(|| LowerError::Internal(format!("erased handle root {value:?}")))?,
                class,
                false,
                "ref",
            )?,
            ResolvedPlaceRootKind::Provider {
                value,
                provider_class,
                class,
                ..
            } => self.place_terminal_for_carrier(value, provider_class, class, true, "provider")?,
            ResolvedPlaceRootKind::Ptr { addr, space, class } => PlaceTerminal::Ptr {
                addr: self.local_value(addr)?,
                space,
                class,
                lane: self.body.value_class(addr).and_then(PackedLane::of_ref),
            },
        };

        for elem in resolved.path.iter() {
            terminal = match (terminal, elem) {
                (PlaceTerminal::Reference { reference, class }, elem)
                    if !matches!(elem, ResolvedPlaceElem::Deref { .. }) =>
                {
                    let Lowered::Value((reference, class)) =
                        self.project_memory_reference(reference, &class, elem)?
                    else {
                        return Ok(Lowered::Terminated);
                    };
                    PlaceTerminal::Reference { reference, class }
                }
                (
                    PlaceTerminal::Object { value, .. },
                    ResolvedPlaceElem::Field { field, class },
                ) => {
                    let idx = self.index_value(field.0.into());
                    PlaceTerminal::Object {
                        value: self.fb.insert_inst(
                            ObjProj::new(self.module.inst_set(), smallvec![value, idx]),
                            self.module.ty_for_object_projection(class)?,
                        ),
                        class: class.clone(),
                    }
                }
                (
                    PlaceTerminal::Object {
                        value,
                        class: base_class,
                    },
                    ResolvedPlaceElem::Index { index, class },
                ) => {
                    let index = self.checked_index_value(&base_class, index)?;
                    PlaceTerminal::Object {
                        value: self.fb.insert_inst(
                            ObjIndex::new(self.module.inst_set(), value, index),
                            self.module.ty_for_object_projection(class)?,
                        ),
                        class: class.clone(),
                    }
                }
                (
                    PlaceTerminal::Object { value, .. },
                    ResolvedPlaceElem::VariantField {
                        variant,
                        field,
                        class,
                    },
                ) => {
                    let variant_ref = self.variant_ref(*variant)?;
                    let field = self.index_value(field.0.into());
                    let value = self.fb.insert_inst(
                        EnumAssertVariantRef::new(self.module.inst_set(), value, variant_ref),
                        self.fb.type_of(value),
                    );
                    PlaceTerminal::Object {
                        value: self.fb.insert_inst(
                            EnumProj::new(self.module.inst_set(), value, variant_ref, field),
                            self.module.ty_for_object_projection(class)?,
                        ),
                        class: class.clone(),
                    }
                }
                (PlaceTerminal::Const { value, .. }, ResolvedPlaceElem::Field { field, class }) => {
                    let idx = self.index_value(field.0.into());
                    PlaceTerminal::Const {
                        value: self.fb.insert_inst(
                            ConstProj::new(self.module.inst_set(), smallvec![value, idx]),
                            self.module.ty_for_const_projection(class)?,
                        ),
                        class: class.clone(),
                    }
                }
                (
                    PlaceTerminal::Const {
                        value,
                        class: base_class,
                    },
                    ResolvedPlaceElem::Index { index, class },
                ) => {
                    let index = self.checked_index_value(&base_class, index)?;
                    PlaceTerminal::Const {
                        value: self.fb.insert_inst(
                            ConstIndex::new(self.module.inst_set(), value, index),
                            self.module.ty_for_const_projection(class)?,
                        ),
                        class: class.clone(),
                    }
                }
                (
                    PlaceTerminal::Ptr {
                        addr,
                        space,
                        class: base_class,
                        lane: None,
                    },
                    ResolvedPlaceElem::Field { field, class },
                ) => {
                    let placement = RuntimeMemoryLayout::for_space(self.module.db, space)
                        .field_placement(&base_class, *field)?;
                    PlaceTerminal::Ptr {
                        addr: self.offset_address_unscaled(addr, placement.offset)?,
                        space,
                        class: class.clone(),
                        lane: PackedLane::from_placement(placement),
                    }
                }
                // A packed newtype's field lies in its newtype's lane, which
                // has no address when the field is narrowed to it.
                (
                    PlaceTerminal::Ptr {
                        addr,
                        space,
                        class: base_class,
                        lane: Some(lane),
                    },
                    ResolvedPlaceElem::Field { field, class },
                ) if is_packed_newtype(self.module.db, &base_class) => {
                    let placement = RuntimeMemoryLayout::for_space(self.module.db, space)
                        .field_placement(&base_class, *field)?;
                    PlaceTerminal::Ptr {
                        addr,
                        space,
                        class: class.clone(),
                        lane: Some(PackedLane {
                            partial: lane.partial || placement.partial,
                            ..lane
                        }),
                    }
                }
                (
                    PlaceTerminal::Ptr {
                        addr,
                        space,
                        class: base_class,
                        lane: None,
                    },
                    ResolvedPlaceElem::Index { index, class },
                ) => {
                    let address = self.module.address_int_ty(space);
                    let idx = self.checked_index_value(&base_class, index)?;
                    let idx = self.cast_scalar(idx, address)?;
                    let scale = self.ptr_index_stride_for_space(&base_class, space)?;
                    let scaled = if scale == 1 {
                        idx
                    } else {
                        let scale = self
                            .fb
                            .make_imm_value(Immediate::from_i256(I256::from(scale), address));
                        self.fb
                            .insert_inst(Mul::new(self.module.inst_set(), idx, scale), address)
                    };
                    let addr = self.coerce_value_to_ty(addr, self.module.address_ty(space))?;
                    PlaceTerminal::Ptr {
                        addr: self.offset_address(addr, scaled)?,
                        space,
                        class: class.clone(),
                        lane: None,
                    }
                }
                (
                    PlaceTerminal::Ptr {
                        addr,
                        space,
                        lane: None,
                        ..
                    },
                    ResolvedPlaceElem::VariantField {
                        variant,
                        field,
                        class,
                    },
                ) => PlaceTerminal::Ptr {
                    addr: self.offset_ptr_variant_field_address(addr, *variant, *field, space)?,
                    space,
                    class: class.clone(),
                    lane: None,
                },
                (terminal, ResolvedPlaceElem::Deref { carrier_class, .. }) => {
                    let value = self.load_terminal_value(&terminal, carrier_class)?;
                    self.place_terminal_from_loaded_carrier(value, carrier_class)?
                }
                (terminal, elem) => {
                    return Err(LowerError::Unsupported(format!(
                        "unsupported place projection terminal `{terminal_kind}` with `{elem:?}`",
                        terminal_kind = match terminal {
                            PlaceTerminal::Reference { .. } => "memory reference",
                            PlaceTerminal::StackPtr { .. } => "stack ptr",
                            PlaceTerminal::Ptr { .. } => "ptr",
                            PlaceTerminal::Object { .. } => "object",
                            PlaceTerminal::Const { .. } => "const",
                        }
                    )));
                }
            };
        }
        Ok(Lowered::Value((terminal, result_class)))
    }

    fn load_from_place(
        &mut self,
        place: &RuntimePlace<'db>,
    ) -> Result<Lowered<ValueId>, LowerError> {
        let Lowered::Value((terminal, class)) = self.resolve_place_full(place)? else {
            return Ok(Lowered::Terminated);
        };
        Ok(Lowered::Value(match terminal {
            PlaceTerminal::Reference { reference, .. } => self.load_referent(reference, &class)?,
            PlaceTerminal::StackPtr { addr, class } => {
                let ty = self.module.ty_for_class(&class)?;
                self.fb
                    .insert_inst(Mload::new(self.module.inst_set(), addr, ty), ty)
            }
            PlaceTerminal::Object { value, .. } => self.fb.insert_inst(
                ObjLoad::new(self.module.inst_set(), value),
                self.module.ty_for_class(&class)?,
            ),
            PlaceTerminal::Const { value, .. } => self.fb.insert_inst(
                ConstLoad::new(self.module.inst_set(), value),
                self.module.ty_for_class(&class)?,
            ),
            PlaceTerminal::Ptr {
                addr,
                space,
                class,
                lane,
            } => self.load_from_ptr_lane(addr, space, lane, &class)?,
        }))
    }

    fn materialize_place_to_object(
        &mut self,
        place: &RuntimePlace<'db>,
        dst: Option<RLocalId>,
    ) -> Result<Lowered<ValueId>, LowerError> {
        let dst_local = dst.ok_or_else(|| {
            LowerError::Internal("materialize-place-to-object missing destination".to_string())
        })?;
        let class = self.body.value_class(dst_local).ok_or_else(|| {
            LowerError::Internal(
                "materialize-place-to-object missing destination class".to_string(),
            )
        })?;
        let RuntimeClass::Ref {
            pointee,
            kind: RefKind::Object,
            ..
        } = class
        else {
            return Err(LowerError::Internal(
                "materialize-place-to-object destination is not an object ref".to_string(),
            ));
        };
        let RuntimeClass::AggregateValue { layout } = **pointee else {
            return Err(LowerError::Internal(
                "materialize-place-to-object destination is not aggregate-backed".to_string(),
            ));
        };
        let layout_ty = self.module.ty_for_layout(layout)?;
        let object = self.fb.insert_inst(
            ObjAlloc::new(self.module.inst_set(), layout_ty),
            self.fb.module_builder.objref_type(layout_ty),
        );
        let Lowered::Value(terminal) = self.resolve_place(place)? else {
            return Ok(Lowered::Terminated);
        };
        let source = self.copy_source_for_terminal(terminal)?;
        self.copy_source_into_object(source, &RuntimeClass::AggregateValue { layout }, object)?;
        Ok(Lowered::Value(object))
    }

    fn copy_source_for_local(
        &mut self,
        local: RLocalId,
        value: ValueId,
    ) -> Result<CopySource<'db>, LowerError> {
        let class = self.body.value_class(local).cloned().ok_or_else(|| {
            LowerError::Internal(format!("missing runtime class for local {local:?}"))
        })?;
        Ok(match class {
            RuntimeClass::Ref {
                pointee,
                kind: RefKind::Native,
                ..
            } => {
                let reference = self.load_memory_reference(value)?;
                CopySource::Value {
                    value: self.load_referent(reference, &pointee)?,
                    class: *pointee,
                }
            }
            RuntimeClass::Ref {
                pointee,
                kind: RefKind::Object,
                ..
            } => CopySource::Object {
                value,
                class: *pointee,
            },
            RuntimeClass::Ref {
                pointee,
                kind: RefKind::Const,
                ..
            } => CopySource::Const {
                value,
                class: *pointee,
            },
            RuntimeClass::RawAddr { space, .. } => CopySource::Ptr {
                addr: value,
                space,
                class,
                lane: None,
            },
            _ => CopySource::Value { value, class },
        })
    }

    fn copy_source_for_terminal(
        &mut self,
        terminal: PlaceTerminal<'db>,
    ) -> Result<CopySource<'db>, LowerError> {
        Ok(match terminal {
            PlaceTerminal::Reference { reference, class } => CopySource::Value {
                value: self.load_referent(reference, &class)?,
                class,
            },
            PlaceTerminal::StackPtr { addr, class } => {
                let ty = self.module.ty_for_class(&class)?;
                CopySource::Value {
                    value: self
                        .fb
                        .insert_inst(Mload::new(self.module.inst_set(), addr, ty), ty),
                    class,
                }
            }
            PlaceTerminal::Object { value, class } => CopySource::Object { value, class },
            PlaceTerminal::Const { value, class } => CopySource::Const { value, class },
            PlaceTerminal::Ptr {
                addr,
                space,
                class,
                lane,
            } => CopySource::Ptr {
                addr,
                space,
                class,
                lane,
            },
        })
    }

    fn copy_source_into_object(
        &mut self,
        source: CopySource<'db>,
        class: &RuntimeClass<'db>,
        object: ValueId,
    ) -> Result<(), LowerError> {
        if let CopySource::Const {
            value,
            class: source_class,
        } = &source
            && source_class == class
            && matches!(class, RuntimeClass::AggregateValue { .. })
        {
            let class_ty = self.module.ty_for_class(class)?;
            let object_ty = self.fb.module_builder.objref_type(class_ty);
            let const_ty = self.fb.module_builder.constref_type(class_ty);
            if self.fb.type_of(object) != object_ty || self.fb.type_of(*value) != const_ty {
                return Err(LowerError::Internal(format!(
                    "const object copy type mismatch: object={:?} const={:?} class={class:?}",
                    self.fb.type_of(object),
                    self.fb.type_of(*value),
                )));
            }
            let loaded = self
                .fb
                .insert_inst(ConstLoad::new(self.module.inst_set(), *value), class_ty);
            self.fb
                .insert_inst_no_result(ObjStore::new(self.module.inst_set(), object, loaded));
            return Ok(());
        }

        if !matches!(class, RuntimeClass::AggregateValue { .. }) {
            let value = self.load_copy_source_leaf(&source, class)?;
            self.fb
                .insert_inst_no_result(ObjStore::new(self.module.inst_set(), object, value));
            return Ok(());
        }

        // A value of the object's own type stores whole: copying it field by field
        // would only extract and store each leaf unchanged.
        if let CopySource::Value { value, .. } = &source
            && self.fb.type_of(object)
                == self.fb.module_builder.objref_type(self.fb.type_of(*value))
        {
            self.fb
                .insert_inst_no_result(ObjStore::new(self.module.inst_set(), object, *value));
            return Ok(());
        }

        self.copy_aggregate_source_into_object(source, class, object)
    }

    fn materialize_const_object(
        &mut self,
        value: ValueId,
        pointee: &RuntimeClass<'db>,
    ) -> Result<(ValueId, Type), LowerError> {
        let pointee_ty = self.module.ty_for_class(pointee)?;
        let object_ty = self.fb.module_builder.objref_type(pointee_ty);
        let object = self
            .fb
            .insert_inst(ObjAlloc::new(self.module.inst_set(), pointee_ty), object_ty);
        self.copy_source_into_object(
            CopySource::Const {
                value,
                class: pointee.clone(),
            },
            pointee,
            object,
        )?;
        Ok((object, pointee_ty))
    }

    fn materialize_object_stack_addr(
        &mut self,
        object: ValueId,
        pointee_ty: Type,
        mem_addr_ty: Type,
    ) -> Result<ValueId, LowerError> {
        let ptr_ty = self.fb.ptr_type(pointee_ty);
        let ptr = self.fb.insert_inst(
            ObjMaterializeStack::new(self.module.inst_set(), object),
            ptr_ty,
        );
        self.coerce_value_to_ty(ptr, mem_addr_ty)
    }

    fn load_copy_source_leaf(
        &mut self,
        source: &CopySource<'db>,
        class: &RuntimeClass<'db>,
    ) -> Result<ValueId, LowerError> {
        Ok(match source {
            CopySource::Value {
                value,
                class: source_class,
            } => {
                if matches!(source_class, RuntimeClass::AggregateValue { .. }) {
                    return Err(LowerError::Internal(format!(
                        "leaf copy source must not stay aggregate-valued: source={source_class:?} target={class:?}",
                    )));
                }
                let ty = self.module.ty_for_class(class)?;
                self.coerce_value_to_ty(*value, ty)?
            }
            CopySource::Object {
                value,
                class: source_class,
            } => {
                if matches!(source_class, RuntimeClass::AggregateValue { .. }) {
                    return Err(LowerError::Internal(format!(
                        "leaf object copy source must not stay aggregate-valued: source={source_class:?} target={class:?}",
                    )));
                }
                self.fb.insert_inst(
                    ObjLoad::new(self.module.inst_set(), *value),
                    self.module.ty_for_class(class)?,
                )
            }
            CopySource::Const { value, .. } => self.fb.insert_inst(
                ConstLoad::new(self.module.inst_set(), *value),
                self.module.ty_for_class(class)?,
            ),
            CopySource::Ptr {
                addr,
                space,
                class: source_class,
                lane,
            } => {
                if matches!(source_class, RuntimeClass::AggregateValue { .. }) {
                    return Err(LowerError::Internal(format!(
                        "leaf ptr copy source must not stay aggregate-valued: source={source_class:?} target={class:?}",
                    )));
                }
                self.load_from_ptr_lane(*addr, *space, *lane, class)?
            }
        })
    }

    fn copy_source_class<'b>(&self, source: &'b CopySource<'db>) -> &'b RuntimeClass<'db> {
        match source {
            CopySource::Value { class, .. }
            | CopySource::Object { class, .. }
            | CopySource::Const { class, .. }
            | CopySource::Ptr { class, .. } => class,
        }
    }

    fn copy_aggregate_source_into_object(
        &mut self,
        source: CopySource<'db>,
        class: &RuntimeClass<'db>,
        object: ValueId,
    ) -> Result<(), LowerError> {
        let RuntimeClass::AggregateValue { layout: dst_layout } = class else {
            return Err(LowerError::Internal(
                "aggregate source copy requires aggregate class".to_string(),
            ));
        };
        let src_layout = self
            .copy_source_class(&source)
            .aggregate_layout()
            .ok_or_else(|| {
                LowerError::Internal(
                    "aggregate copy source must retain its source layout".to_string(),
                )
            })?;
        match (
            src_layout.data(self.module.db),
            dst_layout.data(self.module.db),
        ) {
            (Layout::Struct(src), Layout::Struct(dst)) => {
                if src.fields.len() != dst.fields.len() {
                    return Err(LowerError::Internal(format!(
                        "struct copy field count mismatch: src={} dst={}",
                        src.fields.len(),
                        dst.fields.len(),
                    )));
                }
                for (idx, (src_field, dst_field)) in
                    src.fields.iter().zip(dst.fields.iter()).enumerate()
                {
                    let field_idx = self.index_value(idx as u64);
                    let field_object = self.fb.insert_inst(
                        ObjProj::new(self.module.inst_set(), smallvec![object, field_idx]),
                        self.module.ty_for_object_projection(dst_field)?,
                    );
                    let field_source = match &source {
                        CopySource::Value { value, .. } => CopySource::Value {
                            value: self.extract_aggregate_field(*value, idx, src_field)?,
                            class: src_field.clone(),
                        },
                        CopySource::Object { value, .. } => CopySource::Object {
                            value: self.fb.insert_inst(
                                ObjProj::new(self.module.inst_set(), smallvec![*value, field_idx]),
                                self.module.ty_for_object_projection(src_field)?,
                            ),
                            class: src_field.clone(),
                        },
                        CopySource::Const { value, .. } => CopySource::Const {
                            value: self.fb.insert_inst(
                                ConstProj::new(
                                    self.module.inst_set(),
                                    smallvec![*value, field_idx],
                                ),
                                self.module.ty_for_const_projection(src_field)?,
                            ),
                            class: src_field.clone(),
                        },
                        CopySource::Ptr {
                            addr, space, lane, ..
                        } => {
                            let placement = RuntimeMemoryLayout::for_space(self.module.db, *space)
                                .struct_field_placement(&src, idx)?;
                            CopySource::Ptr {
                                addr: self.offset_address_unscaled(*addr, placement.offset)?,
                                space: *space,
                                class: src_field.clone(),
                                // A packed newtype's field lies in its lane.
                                lane: lane.or_else(|| PackedLane::from_placement(placement)),
                            }
                        }
                    };
                    self.copy_source_into_object(field_source, dst_field, field_object)?;
                }
                Ok(())
            }
            (Layout::Array(src), Layout::Array(dst)) => {
                if src.len != dst.len {
                    return Err(LowerError::Internal(format!(
                        "array copy length mismatch: src={} dst={}",
                        src.len, dst.len,
                    )));
                }
                for idx in 0..src.len as usize {
                    let elem_idx = self.index_value(idx as u64);
                    let elem_object = self.fb.insert_inst(
                        ObjIndex::new(self.module.inst_set(), object, elem_idx),
                        self.module.ty_for_object_projection(&dst.elem)?,
                    );
                    let elem_source = match &source {
                        CopySource::Value { value, .. } => CopySource::Value {
                            value: self.extract_aggregate_field(*value, idx, &src.elem)?,
                            class: src.elem.clone(),
                        },
                        CopySource::Object { value, .. } => CopySource::Object {
                            value: self.fb.insert_inst(
                                ObjIndex::new(self.module.inst_set(), *value, elem_idx),
                                self.module.ty_for_object_projection(&src.elem)?,
                            ),
                            class: src.elem.clone(),
                        },
                        CopySource::Const { value, .. } => CopySource::Const {
                            value: self.fb.insert_inst(
                                ConstIndex::new(self.module.inst_set(), *value, elem_idx),
                                self.module.ty_for_const_projection(&src.elem)?,
                            ),
                            class: src.elem.clone(),
                        },
                        CopySource::Ptr { addr, space, .. } => CopySource::Ptr {
                            addr: self.offset_ptr_array_elem_address(*addr, &src, idx, *space)?,
                            space: *space,
                            class: src.elem.clone(),
                            lane: None,
                        },
                    };
                    self.copy_source_into_object(elem_source, &dst.elem, elem_object)?;
                }
                Ok(())
            }
            (Layout::Enum(_), Layout::Enum(dst)) => self.copy_enum_source_into_object(
                source,
                *dst_layout,
                dst.variants.as_ref(),
                object,
            ),
            (Layout::Struct(_), Layout::Array(_) | Layout::Enum(_))
            | (Layout::Array(_), Layout::Struct(_) | Layout::Enum(_))
            | (Layout::Enum(_), Layout::Struct(_) | Layout::Array(_)) => Err(LowerError::Internal(
                "aggregate copy layout kind mismatch".to_string(),
            )),
        }
    }

    fn copy_enum_source_into_object(
        &mut self,
        source: CopySource<'db>,
        dst_layout: LayoutId<'db>,
        dst_variants: &[mir::runtime::EnumVariantLayout<'db>],
        object: ValueId,
    ) -> Result<(), LowerError> {
        let source_class = self.copy_source_class(&source).clone();
        let RuntimeClass::AggregateValue { layout: src_layout } = source_class else {
            return Err(LowerError::Internal(
                "enum copy source must carry an enum aggregate class".to_string(),
            ));
        };
        let Layout::Enum(src_enum) = src_layout.data(self.module.db) else {
            return Err(LowerError::Internal(
                "enum copy source layout must be an enum".to_string(),
            ));
        };
        if dst_variants.is_empty() {
            return Err(LowerError::Internal(
                "cannot copy empty enum layout into object".to_string(),
            ));
        }
        if src_enum.variants.len() != dst_variants.len() {
            return Err(LowerError::Internal(format!(
                "enum copy source/destination variant count mismatch: src={} dst={}",
                src_enum.variants.len(),
                dst_variants.len()
            )));
        }

        let source = match source {
            CopySource::Const { value, class } => CopySource::Value {
                value: self.fb.insert_inst(
                    ConstLoad::new(self.module.inst_set(), value),
                    self.module.ty_for_class(&class)?,
                ),
                class,
            },
            CopySource::Ptr { addr, space, .. } => CopySource::Value {
                value: self.load_aggregate_from_ptr(
                    addr,
                    ReferentLayout::Raw(space),
                    src_layout,
                )?,
                class: RuntimeClass::AggregateValue { layout: src_layout },
            },
            source => source,
        };

        let tag = match &source {
            CopySource::Value { value, .. } => self.fb.insert_inst(
                EnumTag::new(self.module.inst_set(), *value),
                self.module.enum_tag_ty(src_layout)?,
            ),
            CopySource::Object { value, .. } => self.fb.insert_inst(
                EnumGetTag::new(self.module.inst_set(), *value),
                self.module.enum_tag_ty(src_layout)?,
            ),
            CopySource::Const { .. } => unreachable!("const enum sources are normalized to values"),
            CopySource::Ptr { .. } => unreachable!("ptr enum sources are normalized to values"),
        };

        let entry = self
            .fb
            .current_block()
            .expect("enum copy requires a current block");
        let done = self.fb.append_block();
        let invalid = self.fb.append_block();
        let mut cases = Vec::with_capacity(dst_variants.len());
        let mut blocks = Vec::with_capacity(dst_variants.len());
        for (idx, _) in dst_variants.iter().enumerate() {
            let block = self.fb.append_block();
            cases.push((
                self.fb
                    .make_imm_value(self.module.enum_tag_immediate(src_layout, idx as u16)?),
                block,
            ));
            blocks.push(block);
        }
        self.fb.insert_inst_no_result(BrTable::new(
            self.module.inst_set(),
            tag,
            Some(invalid),
            cases,
        ));

        for (idx, block) in blocks.into_iter().enumerate() {
            self.fb.switch_to_block(block);
            self.copy_enum_variant_into_object(
                &source,
                src_layout,
                src_enum.variants[idx].fields.as_ref(),
                dst_layout,
                dst_variants[idx].fields.as_ref(),
                VariantId {
                    enum_layout: src_layout,
                    index: idx as u16,
                },
                VariantId {
                    enum_layout: dst_layout,
                    index: idx as u16,
                },
                object,
            )?;
            self.fb
                .insert_inst_no_result(Jump::new(self.module.inst_set(), done));
        }

        self.fb.switch_to_block(invalid);
        self.fb
            .insert_inst_no_result(Unreachable::new(self.module.inst_set()));

        self.fb.switch_to_block(done);
        let _ = entry;
        Ok(())
    }

    #[allow(clippy::too_many_arguments)]
    fn copy_enum_variant_into_object(
        &mut self,
        source: &CopySource<'db>,
        src_layout: LayoutId<'db>,
        src_fields: &[RuntimeClass<'db>],
        dst_layout: LayoutId<'db>,
        dst_fields: &[RuntimeClass<'db>],
        src_variant: VariantId<'db>,
        dst_variant: VariantId<'db>,
        object: ValueId,
    ) -> Result<(), LowerError> {
        if src_fields.len() != dst_fields.len() {
            return Err(LowerError::Internal(format!(
                "enum variant payload arity mismatch: src_layout={src_layout:?} dst_layout={dst_layout:?} src_variant={} dst_variant={} src_fields={} dst_fields={}",
                src_variant.index,
                dst_variant.index,
                src_fields.len(),
                dst_fields.len()
            )));
        }

        self.fb.insert_inst_no_result(EnumSetTag::new(
            self.module.inst_set(),
            object,
            self.variant_ref(dst_variant)?,
        ));
        if src_fields.is_empty() {
            return Ok(());
        }

        let asserted_object = match source {
            CopySource::Object { value, .. } => Some(self.fb.insert_inst(
                EnumAssertVariantRef::new(
                    self.module.inst_set(),
                    *value,
                    self.variant_ref(src_variant)?,
                ),
                self.fb.type_of(*value),
            )),
            CopySource::Value { value, .. } => {
                self.fb.insert_inst_no_result(EnumAssertVariant::new(
                    self.module.inst_set(),
                    *value,
                    self.variant_ref(src_variant)?,
                ));
                None
            }
            CopySource::Const { .. } => unreachable!("const enum sources are normalized to values"),
            CopySource::Ptr { .. } => unreachable!("ptr enum sources are normalized to values"),
        };

        for (idx, (src_field, dst_field)) in src_fields.iter().zip(dst_fields.iter()).enumerate() {
            let field_idx = self.index_value(idx as u64);
            let field_object = self.fb.insert_inst(
                EnumProj::new(
                    self.module.inst_set(),
                    object,
                    self.variant_ref(dst_variant)?,
                    field_idx,
                ),
                self.module.ty_for_object_projection(dst_field)?,
            );
            let field_source = match source {
                CopySource::Value { value, .. } => CopySource::Value {
                    value: self.fb.insert_inst(
                        EnumExtract::new(
                            self.module.inst_set(),
                            *value,
                            self.variant_ref(src_variant)?,
                            field_idx,
                        ),
                        self.module.ty_for_class(src_field)?,
                    ),
                    class: src_field.clone(),
                },
                CopySource::Object { .. } => CopySource::Object {
                    value: self.fb.insert_inst(
                        EnumProj::new(
                            self.module.inst_set(),
                            asserted_object.expect("object enum copy should assert variant once"),
                            self.variant_ref(src_variant)?,
                            field_idx,
                        ),
                        self.module.ty_for_object_projection(src_field)?,
                    ),
                    class: src_field.clone(),
                },
                CopySource::Const { .. } => {
                    unreachable!("const enum sources are normalized to values")
                }
                CopySource::Ptr { .. } => {
                    return Err(LowerError::Unsupported(
                        "copying enum aggregates from non-memory providers is not supported yet"
                            .to_string(),
                    ));
                }
            };
            self.copy_source_into_object(field_source, dst_field, field_object)?;
        }
        Ok(())
    }

    fn addr_of_place(
        &mut self,
        place: &RuntimePlace<'db>,
        dst: Option<RLocalId>,
    ) -> Result<Lowered<ValueId>, LowerError> {
        let Lowered::Value(terminal) = self.resolve_place(place)? else {
            return Ok(Lowered::Terminated);
        };
        match terminal {
            PlaceTerminal::Reference { reference, .. } => {
                Ok(Lowered::Value(self.store_memory_reference(reference)?))
            }
            PlaceTerminal::Object { value, .. } => {
                let value = if dst.is_some_and(|dst| {
                    matches!(
                        self.body.value_class(dst),
                        Some(RuntimeClass::Ref {
                            kind: RefKind::Native,
                            ..
                        })
                    )
                }) {
                    self.export_object_reference(value)?
                } else {
                    value
                };
                Ok(Lowered::Value(value))
            }
            PlaceTerminal::Const { value, .. } => {
                if let Some(dst) = dst
                    && matches!(
                        self.body.value_class(dst),
                        Some(RuntimeClass::Ref {
                            kind: RefKind::Const,
                            ..
                        })
                    )
                {
                    return Ok(Lowered::Value(value));
                }
                Err(LowerError::Unsupported(
                    "borrowing const-backed places requires a const-backed destination".to_string(),
                ))
            }
            PlaceTerminal::Ptr {
                lane: Some(lane), ..
            } if lane.partial => Err(LowerError::Internal(
                "a storage field read and written as a lane has no address".to_string(),
            )),
            PlaceTerminal::StackPtr { addr, .. } | PlaceTerminal::Ptr { addr, .. } => {
                if let Some(dst) = dst
                    && matches!(
                        self.body.value_class(dst),
                        Some(RuntimeClass::Ref {
                            kind: RefKind::Provider {
                                space: AddressSpace::Memory,
                                ..
                            },
                            ..
                        }) | Some(RuntimeClass::Ref {
                            kind: RefKind::Object | RefKind::Const,
                            ..
                        })
                    )
                {
                    return Err(LowerError::Unsupported(
                        "memory providers require object-backed places, not raw pointers"
                            .to_string(),
                    ));
                }
                Ok(Lowered::Value(addr))
            }
        }
    }

    fn store_to_place(
        &mut self,
        place: &RuntimePlace<'db>,
        src: ValueId,
    ) -> Result<Lowered<()>, LowerError> {
        let Lowered::Value(terminal) = self.resolve_place(place)? else {
            return Ok(Lowered::Terminated);
        };
        match terminal {
            PlaceTerminal::Reference { reference, class } => {
                self.store_referent(reference, &class, src)?;
                Ok(Lowered::Value(()))
            }
            PlaceTerminal::StackPtr { addr, class } => {
                let ty = self.module.ty_for_class(&class)?;
                let src = self.coerce_value_to_ty(src, ty)?;
                self.fb
                    .insert_inst_no_result(Mstore::new(self.module.inst_set(), addr, src, ty));
                Ok(Lowered::Value(()))
            }
            PlaceTerminal::Ptr {
                addr,
                space,
                class,
                lane,
            } => {
                self.store_to_ptr_lane(addr, space, lane, &class, src)?;
                Ok(Lowered::Value(()))
            }
            PlaceTerminal::Object { value, class } => {
                if !matches!(
                    class,
                    RuntimeClass::Scalar(_)
                        | RuntimeClass::Ref { .. }
                        | RuntimeClass::RawAddr { .. }
                ) {
                    return Err(LowerError::Unsupported(
                        "object place store requires scalar/raw subobject".to_string(),
                    ));
                }
                self.fb
                    .insert_inst_no_result(ObjStore::new(self.module.inst_set(), value, src));
                Ok(Lowered::Value(()))
            }
            PlaceTerminal::Const { .. } => Err(LowerError::Unsupported(
                "cannot store into const-backed places".to_string(),
            )),
        }
    }

    fn copy_into_place(
        &mut self,
        place: &RuntimePlace<'db>,
        src: RLocalId,
    ) -> Result<Lowered<()>, LowerError> {
        let src_value = self.local_value(src)?;
        let Lowered::Value((terminal, dst_class)) = self.resolve_place_full(place)? else {
            return Ok(Lowered::Terminated);
        };
        match terminal {
            PlaceTerminal::Reference { reference, .. } => {
                let source = self.copy_source_for_local(src, src_value)?;
                let value = self.copy_source_value(source, &dst_class)?;
                self.store_referent(reference, &dst_class, value)?;
                Ok(Lowered::Value(()))
            }
            PlaceTerminal::StackPtr { .. } => Err(LowerError::Internal(
                "aggregate CopyInto unexpectedly targeted a scalar stack slot".to_string(),
            )),
            PlaceTerminal::Object { value, .. } => {
                let source = self.copy_source_for_local(src, src_value)?;
                self.copy_source_into_object(source, &dst_class, value)?;
                Ok(Lowered::Value(()))
            }
            PlaceTerminal::Const { .. } => Err(LowerError::Unsupported(
                "cannot copy into const-backed places".to_string(),
            )),
            PlaceTerminal::Ptr {
                addr, space, lane, ..
            } => {
                let source = self.copy_source_for_local(src, src_value)?;
                let value = self.copy_source_value(source, &dst_class)?;
                match lane {
                    Some(_) => self.store_to_ptr_lane(addr, space, lane, &dst_class, value)?,
                    None => self.copy_to_ptr(addr, space, &dst_class, value)?,
                }
                Ok(Lowered::Value(()))
            }
        }
    }

    fn copy_to_ptr(
        &mut self,
        addr: ValueId,
        space: AddressSpace,
        class: &RuntimeClass<'db>,
        src: ValueId,
    ) -> Result<(), LowerError> {
        self.copy_memory_value(addr, ReferentLayout::Raw(space), class, src)
    }

    fn copy_memory_value(
        &mut self,
        addr: ValueId,
        memory: ReferentLayout,
        class: &RuntimeClass<'db>,
        src: ValueId,
    ) -> Result<(), LowerError> {
        match class {
            RuntimeClass::Scalar(_) | RuntimeClass::Ref { .. } | RuntimeClass::RawAddr { .. } => {
                match memory {
                    ReferentLayout::Raw(space) => self.store_to_ptr(addr, space, class, src),
                    ReferentLayout::Object => {
                        let ty = self.module.ty_for_class(class)?;
                        self.fb.insert_inst_no_result(Mstore::new(
                            self.module.inst_set(),
                            addr,
                            src,
                            ty,
                        ));
                        Ok(())
                    }
                }
            }
            RuntimeClass::AggregateValue { .. } if self.memory_matches_value(memory, class) => {
                let ty = self.module.ty_for_class(class)?;
                self.fb
                    .insert_inst_no_result(Mstore::new(self.module.inst_set(), addr, src, ty));
                Ok(())
            }
            RuntimeClass::AggregateValue { layout } => match layout.data(self.module.db) {
                Layout::Struct(data) => {
                    // Packed fields of one word are combined and stored once.
                    // The struct owns all of its words, so the word's other
                    // bytes are padding and need not be read first.
                    let mut packed: Option<(u64, ValueId)> = None;
                    for (idx, field) in data.fields.iter().enumerate() {
                        let field_value = self.extract_aggregate_field(src, idx, field)?;
                        let expected_ty = self.module.ty_for_class(field)?;
                        let actual_ty = self.fb.type_of(field_value);
                        if actual_ty != expected_ty {
                            return Err(LowerError::Internal(format!(
                                "copy-to-ptr struct field type mismatch: layout={layout:?} idx={idx} class={field:?} expected_ty={expected_ty:?} actual_ty={actual_ty:?} src_ty={:?}",
                                self.fb.type_of(src)
                            )));
                        }
                        let space = match memory {
                            ReferentLayout::Object => {
                                let field_addr =
                                    self.referent_field_address(addr, memory, class, idx)?;
                                self.copy_memory_value(field_addr, memory, field, field_value)?;
                                continue;
                            }
                            ReferentLayout::Raw(space) => space,
                        };
                        let placement = RuntimeMemoryLayout::for_space(self.module.db, space)
                            .struct_field_placement(&data, idx)?;
                        // A field without a lane at the word's offset is
                        // zero-sized and does not end the word.
                        if let Some((offset, word)) = packed
                            && placement.offset != offset
                        {
                            let word_addr = self.offset_address_unscaled(addr, offset)?;
                            self.store_word(word_addr, space, word)?;
                            packed = None;
                        }
                        match placement.lane {
                            Some(lane) => {
                                let bits = self.lane_value_bits(field_value, lane, field)?;
                                let word = match packed {
                                    Some((_, word)) => self.fb.insert_inst(
                                        Or::new(self.module.inst_set(), word, bits),
                                        Type::I256,
                                    ),
                                    None => bits,
                                };
                                packed = Some((placement.offset, word));
                            }
                            None => {
                                let field_addr =
                                    self.offset_address_unscaled(addr, placement.offset)?;
                                self.copy_to_ptr(field_addr, space, field, field_value)?;
                            }
                        }
                    }
                    if let (Some((offset, word)), ReferentLayout::Raw(space)) = (packed, memory) {
                        let word_addr = self.offset_address_unscaled(addr, offset)?;
                        self.store_word(word_addr, space, word)?;
                    }
                    Ok(())
                }
                Layout::Array(data) => {
                    for idx in 0..data.len as usize {
                        let field_value = self.extract_aggregate_field(src, idx, &data.elem)?;
                        let expected_ty = self.module.ty_for_class(&data.elem)?;
                        let actual_ty = self.fb.type_of(field_value);
                        if actual_ty != expected_ty {
                            return Err(LowerError::Internal(format!(
                                "copy-to-ptr array elem type mismatch: layout={layout:?} idx={idx} class={:?} expected_ty={expected_ty:?} actual_ty={actual_ty:?} src_ty={:?}",
                                data.elem,
                                self.fb.type_of(src)
                            )));
                        }
                        let elem_addr = self.referent_field_address(addr, memory, class, idx)?;
                        self.copy_memory_value(elem_addr, memory, &data.elem, field_value)?;
                    }
                    Ok(())
                }
                Layout::Enum(data) => self.copy_enum_to_ptr(addr, memory, *layout, &data, src),
            },
        }
    }

    fn copy_enum_to_ptr(
        &mut self,
        addr: ValueId,
        memory: ReferentLayout,
        layout: LayoutId<'db>,
        data: &mir::runtime::EnumLayout<'db>,
        src: ValueId,
    ) -> Result<(), LowerError> {
        if data.variants.is_empty() {
            return Err(LowerError::Internal(
                "cannot copy empty enum layout to pointer".to_string(),
            ));
        }
        let tag = self.fb.insert_inst(
            EnumTag::new(self.module.inst_set(), src),
            self.module.enum_tag_ty(layout)?,
        );
        let done = self.fb.append_block();
        let invalid = self.fb.append_block();
        let mut cases = Vec::with_capacity(data.variants.len());
        let mut blocks = Vec::with_capacity(data.variants.len());
        for (idx, _) in data.variants.iter().enumerate() {
            let block = self.fb.append_block();
            cases.push((
                self.fb
                    .make_imm_value(self.module.enum_tag_immediate(layout, idx as u16)?),
                block,
            ));
            blocks.push(block);
        }
        self.fb.insert_inst_no_result(BrTable::new(
            self.module.inst_set(),
            tag,
            Some(invalid),
            cases,
        ));

        for (idx, block) in blocks.into_iter().enumerate() {
            self.fb.switch_to_block(block);
            let variant = VariantId {
                enum_layout: layout,
                index: idx as u16,
            };
            self.fb.insert_inst_no_result(EnumAssertVariant::new(
                self.module.inst_set(),
                src,
                self.variant_ref(variant)?,
            ));
            let tag_word = self.index_value(idx as u64);
            match memory {
                ReferentLayout::Raw(space) => self.store_to_ptr(
                    addr,
                    space,
                    &RuntimeClass::Scalar(data.tag.clone()),
                    tag_word,
                )?,
                ReferentLayout::Object => {
                    let ty = self.native_tag_ty(layout)?;
                    let value = self.cast_scalar(tag_word, ty)?;
                    self.fb.insert_inst_no_result(Mstore::new(
                        self.module.inst_set(),
                        addr,
                        value,
                        ty,
                    ));
                }
            }
            for (field_idx, field) in data.variants[idx].fields.iter().enumerate() {
                let field_idx_value = self.index_value(field_idx as u64);
                let field_value = self.fb.insert_inst(
                    EnumExtract::new(
                        self.module.inst_set(),
                        src,
                        self.variant_ref(variant)?,
                        field_idx_value,
                    ),
                    self.module.ty_for_class(field)?,
                );
                let field_addr = self.referent_variant_address(addr, memory, variant, field_idx)?;
                self.copy_memory_value(field_addr, memory, field, field_value)?;
            }
            self.fb
                .insert_inst_no_result(Jump::new(self.module.inst_set(), done));
        }

        self.fb.switch_to_block(invalid);
        self.fb
            .insert_inst_no_result(Unreachable::new(self.module.inst_set()));

        self.fb.switch_to_block(done);
        Ok(())
    }

    /// Loads through a pointer that may address a packed storage field.
    fn load_from_ptr_lane(
        &mut self,
        addr: ValueId,
        space: AddressSpace,
        lane: Option<PackedLane>,
        class: &RuntimeClass<'db>,
    ) -> Result<ValueId, LowerError> {
        let Some(lane) = lane else {
            return self.load_from_ptr(addr, space, class);
        };
        let word = self.load_word(addr, space)?;
        self.extract_lane_value(word, lane.lane, class)
    }

    /// Stores through a pointer that may address a packed storage field.
    fn store_to_ptr_lane(
        &mut self,
        addr: ValueId,
        space: AddressSpace,
        lane: Option<PackedLane>,
        class: &RuntimeClass<'db>,
        src: ValueId,
    ) -> Result<(), LowerError> {
        let Some(lane) = lane else {
            return self.store_to_ptr(addr, space, class, src);
        };
        let bits = self.lane_value_bits(src, lane.lane, class)?;
        let word = if lane.shared {
            // Keep the other fields of the word.
            let old = self.load_word(addr, space)?;
            let keep = self.fb.make_imm_value(lane_mask(lane.lane, true));
            let kept = self
                .fb
                .insert_inst(And::new(self.module.inst_set(), old, keep), Type::I256);
            self.fb
                .insert_inst(Or::new(self.module.inst_set(), kept, bits), Type::I256)
        } else {
            bits
        };
        self.store_word(addr, space, word)
    }

    /// The value of class `class` in `lane` of a loaded storage `word`: a
    /// scalar, or a packed newtype, whose field's value lies there.
    fn extract_lane_value(
        &mut self,
        word: ValueId,
        lane: StorageLane,
        class: &RuntimeClass<'db>,
    ) -> Result<ValueId, LowerError> {
        self.lane_value(class, &mut |this, scalar| {
            this.extract_packed_scalar(word, lane, scalar)
        })
    }

    /// `value`, of class `class`, encoded in `lane`'s bytes and moved into
    /// the lane's position, with every other bit zero: a scalar, or a packed
    /// newtype's field.
    fn lane_value_bits(
        &mut self,
        value: ValueId,
        lane: StorageLane,
        class: &RuntimeClass<'db>,
    ) -> Result<ValueId, LowerError> {
        self.lane_bits(value, class, &mut |this, value, scalar| {
            this.packed_scalar_bits(value, lane, scalar)
        })
    }

    /// The value of class `class` whose lane holds the scalar `scalar`
    /// extracts: that scalar, or a packed newtype whose field holds it.
    fn lane_value(
        &mut self,
        class: &RuntimeClass<'db>,
        scalar: &mut impl FnMut(&mut Self, &ScalarClass<'db>) -> Result<ValueId, LowerError>,
    ) -> Result<ValueId, LowerError> {
        match class {
            RuntimeClass::Scalar(class) => scalar(self, class),
            RuntimeClass::AggregateValue { layout } => {
                let Layout::Struct(StructLayout {
                    fields,
                    lane_bytes: Some(_),
                    ..
                }) = layout.data(self.module.db)
                else {
                    return Err(LowerError::Internal(format!(
                        "packed storage lane on a non-scalar field: {class:?}"
                    )));
                };
                let field = self.lane_value(&fields[0], scalar)?;
                let ty = self.module.ty_for_layout(*layout)?;
                Ok(self.fb.insert_inst(
                    AggMake::new(self.module.inst_set(), ty, smallvec![field]),
                    ty,
                ))
            }
            RuntimeClass::Ref { .. } | RuntimeClass::RawAddr { .. } => Err(LowerError::Internal(
                format!("packed storage lane on a non-scalar field: {class:?}"),
            )),
        }
    }

    /// The lane bits `bits` encodes from the scalar that `value`, of class
    /// `class`, holds in its lane: the value itself, or a packed newtype's
    /// field.
    fn lane_bits(
        &mut self,
        value: ValueId,
        class: &RuntimeClass<'db>,
        bits: &mut impl FnMut(&mut Self, ValueId, &ScalarClass<'db>) -> Result<ValueId, LowerError>,
    ) -> Result<ValueId, LowerError> {
        match class {
            RuntimeClass::Scalar(scalar) => bits(self, value, scalar),
            RuntimeClass::AggregateValue { layout } => {
                let Layout::Struct(StructLayout {
                    fields,
                    lane_bytes: Some(_),
                    ..
                }) = layout.data(self.module.db)
                else {
                    return Err(LowerError::Internal(format!(
                        "packed storage lane on a non-scalar field: {class:?}"
                    )));
                };
                let field = self.extract_aggregate_field(value, 0, &fields[0])?;
                self.lane_bits(field, &fields[0], bits)
            }
            RuntimeClass::Ref { .. } | RuntimeClass::RawAddr { .. } => Err(LowerError::Internal(
                format!("packed storage lane on a non-scalar field: {class:?}"),
            )),
        }
    }

    /// The scalar in `lane` of a loaded storage `word`. A lane narrower than
    /// its scalar, a packed newtype's, holds the scalar's low bytes.
    fn extract_packed_scalar(
        &mut self,
        word: ValueId,
        lane: StorageLane,
        scalar: &ScalarClass<'db>,
    ) -> Result<ValueId, LowerError> {
        let mut shifted = if lane.byte_offset == 0 {
            word
        } else {
            let shift = self.index_value(u64::from(lane.bit_offset()));
            self.fb
                .insert_inst(Shr::new(self.module.inst_set(), shift, word), Type::I256)
        };
        let width_mask = lane_mask(
            StorageLane {
                byte_offset: 0,
                byte_width: lane.byte_width,
            },
            false,
        );
        let ty = scalar_ty(scalar);
        if ty == Type::I1 {
            // A bool is one byte; only that byte decides its value.
            let mask = self.fb.make_imm_value(width_mask);
            let byte = self
                .fb
                .insert_inst(And::new(self.module.inst_set(), shifted, mask), Type::I256);
            return Ok(condition_to_i1(&mut self.fb, byte, self.module.inst_set()));
        }
        if lane_narrows(lane, scalar) {
            let mask = self.fb.make_imm_value(width_mask);
            shifted = self
                .fb
                .insert_inst(And::new(self.module.inst_set(), shifted, mask), Type::I256);
            if scalar.is_signed_int() {
                let byte = self.index_value(u64::from(lane.byte_width - 1));
                shifted = self.fb.insert_inst(
                    EvmSignExtend::new(
                        self.module.required_inst::<EvmSignExtend>()?,
                        byte,
                        shifted,
                    ),
                    Type::I256,
                );
            }
        }
        // Truncating to the scalar's width drops the neighbouring fields.
        let is = self.module.inst_set();
        Ok(cast_int_value(
            &mut self.fb,
            is,
            shifted,
            ty,
            scalar.is_signed_int(),
        ))
    }

    /// `src` cleaned to its lane's width and moved into the lane's position,
    /// with every other bit zero. A value that does not fit a lane narrower
    /// than its scalar, a packed newtype's, reverts, as its `SolPacked`
    /// encoding does.
    fn packed_scalar_bits(
        &mut self,
        src: ValueId,
        lane: StorageLane,
        scalar: &ScalarClass<'db>,
    ) -> Result<ValueId, LowerError> {
        let word = self.cast_scalar_with_signedness(src, Type::I256, scalar.is_signed_int())?;
        let width_mask = self.fb.make_imm_value(lane_mask(
            StorageLane {
                byte_offset: 0,
                byte_width: lane.byte_width,
            },
            false,
        ));
        // Signed values are sign-extended to a word; keep only their lane's
        // two's-complement bits, as Solidity stores them.
        let clean = self.fb.insert_inst(
            And::new(self.module.inst_set(), word, width_mask),
            Type::I256,
        );
        if lane_narrows(lane, scalar) {
            let fitted = if scalar.is_signed_int() {
                let byte = self.index_value(u64::from(lane.byte_width - 1));
                self.fb.insert_inst(
                    EvmSignExtend::new(self.module.required_inst::<EvmSignExtend>()?, byte, clean),
                    Type::I256,
                )
            } else {
                clean
            };
            let lost = self
                .fb
                .insert_inst(Ne::new(self.module.inst_set(), fitted, word), Type::I1);
            self.emit_empty_revert(lost)?;
        }
        Ok(if lane.byte_offset == 0 {
            clean
        } else {
            let shift = self.index_value(u64::from(lane.bit_offset()));
            self.fb
                .insert_inst(Shl::new(self.module.inst_set(), shift, clean), Type::I256)
        })
    }

    fn store_word(
        &mut self,
        addr: ValueId,
        space: AddressSpace,
        word: ValueId,
    ) -> Result<(), LowerError> {
        match space {
            AddressSpace::Storage => self.fb.insert_inst_no_result(EvmSstore::new(
                self.module.required_inst::<EvmSstore>()?,
                addr,
                word,
            )),
            AddressSpace::Transient => self.fb.insert_inst_no_result(EvmTstore::new(
                self.module.required_inst::<EvmTstore>()?,
                addr,
                word,
            )),
            other => {
                return Err(LowerError::Internal(format!(
                    "packed storage word store into `{other:?}`"
                )));
            }
        }
        Ok(())
    }

    fn load_from_ptr(
        &mut self,
        addr: ValueId,
        space: AddressSpace,
        class: &RuntimeClass<'db>,
    ) -> Result<ValueId, LowerError> {
        self.load_memory_value(addr, ReferentLayout::Raw(space), class)
    }

    fn load_memory_value(
        &mut self,
        addr: ValueId,
        memory: ReferentLayout,
        class: &RuntimeClass<'db>,
    ) -> Result<ValueId, LowerError> {
        if let RuntimeClass::AggregateValue { layout } = class {
            return self.load_aggregate_from_ptr(addr, memory, *layout);
        }
        let space = match memory {
            ReferentLayout::Object => {
                let ty = self.module.ty_for_class(class)?;
                return Ok(self
                    .fb
                    .insert_inst(Mload::new(self.module.inst_set(), addr, ty), ty));
            }
            ReferentLayout::Raw(space) => space,
        };
        match class {
            RuntimeClass::Scalar(scalar) => self.load_scalar(addr, space, scalar),
            RuntimeClass::Ref {
                kind:
                    RefKind::Provider {
                        space:
                            AddressSpace::Storage
                            | AddressSpace::Transient
                            | AddressSpace::Calldata
                            | AddressSpace::Code,
                        ..
                    },
                ..
            }
            | RuntimeClass::RawAddr { .. }
            | RuntimeClass::Ref {
                kind: RefKind::Native,
                ..
            } => {
                if self.module.is_native_target() && space == AddressSpace::Memory {
                    let ty = self.native_memory_ty(class)?;
                    return Ok(self
                        .fb
                        .insert_inst(Mload::new(self.module.inst_set(), addr, ty), ty));
                }
                self.load_word(addr, space)
            }
            RuntimeClass::AggregateValue { .. } => unreachable!(),
            RuntimeClass::Ref { .. } => Err(LowerError::Unsupported(
                "loading handle values from raw-address places is not supported".to_string(),
            )),
        }
    }

    /// Whether `class` has the same bytes in `memory` as a Sonatina value of
    /// its type, so it moves between them in one load or store. Natively raw
    /// memory takes Sonatina's layout; references and addresses keep raw
    /// encodings of their own.
    fn memory_matches_value(&self, memory: ReferentLayout, class: &RuntimeClass<'db>) -> bool {
        self.module.is_native_target()
            && match memory {
                ReferentLayout::Object => true,
                ReferentLayout::Raw(AddressSpace::Memory) => !self.holds_handle(class),
                ReferentLayout::Raw(_) => false,
            }
    }

    /// Whether `class` is or contains a reference or address.
    fn holds_handle(&self, class: &RuntimeClass<'db>) -> bool {
        let RuntimeClass::AggregateValue { layout } = class else {
            return !matches!(class, RuntimeClass::Scalar(_));
        };
        match layout.data(self.module.db) {
            Layout::Struct(data) => data.fields.iter().any(|field| self.holds_handle(field)),
            Layout::Array(data) => self.holds_handle(&data.elem),
            Layout::Enum(data) => data
                .variants
                .iter()
                .flat_map(|variant| &variant.fields)
                .any(|field| self.holds_handle(field)),
        }
    }

    fn load_aggregate_from_ptr(
        &mut self,
        addr: ValueId,
        memory: ReferentLayout,
        layout: LayoutId<'db>,
    ) -> Result<ValueId, LowerError> {
        let class = RuntimeClass::AggregateValue { layout };
        if self.memory_matches_value(memory, &class) {
            let ty = self.module.ty_for_layout(layout)?;
            return Ok(self
                .fb
                .insert_inst(Mload::new(self.module.inst_set(), addr, ty), ty));
        }
        match layout.data(self.module.db) {
            Layout::Struct(data) => {
                let ty = self.module.ty_for_layout(layout)?;
                let mut values = SmallVec::new();
                // Packed fields of one word share a single load.
                let mut packed: Option<(u64, ValueId)> = None;
                for (idx, field) in data.fields.iter().enumerate() {
                    let field_value = match memory {
                        ReferentLayout::Object => {
                            let field_addr =
                                self.referent_field_address(addr, memory, &class, idx)?;
                            self.load_memory_value(field_addr, memory, field)?
                        }
                        ReferentLayout::Raw(space) => {
                            let placement = RuntimeMemoryLayout::for_space(self.module.db, space)
                                .struct_field_placement(&data, idx)?;
                            match placement.lane {
                                Some(lane) => {
                                    let word = match packed {
                                        Some((offset, word)) if offset == placement.offset => word,
                                        _ => {
                                            let word_addr = self
                                                .offset_address_unscaled(addr, placement.offset)?;
                                            let word = self.load_word(word_addr, space)?;
                                            packed = Some((placement.offset, word));
                                            word
                                        }
                                    };
                                    self.extract_lane_value(word, lane, field)?
                                }
                                None => {
                                    let field_addr =
                                        self.offset_address_unscaled(addr, placement.offset)?;
                                    self.load_from_ptr(field_addr, space, field)?
                                }
                            }
                        }
                    };
                    let expected_ty = self.module.ty_for_class(field)?;
                    let actual_ty = self.fb.type_of(field_value);
                    if actual_ty != expected_ty {
                        return Err(LowerError::Internal(format!(
                            "aggregate ptr load field type mismatch: layout={layout:?} idx={idx} class={field:?} expected_ty={expected_ty:?} actual_ty={actual_ty:?}"
                        )));
                    }
                    values.push(field_value);
                }
                Ok(self
                    .fb
                    .insert_inst(AggMake::new(self.module.inst_set(), ty, values), ty))
            }
            Layout::Array(data) => {
                let ty = self.module.ty_for_layout(layout)?;
                let mut values = SmallVec::new();
                for idx in 0..data.len as usize {
                    let elem_addr = self.referent_field_address(addr, memory, &class, idx)?;
                    let elem = self.load_memory_value(elem_addr, memory, &data.elem)?;
                    let expected_ty = self.module.ty_for_class(&data.elem)?;
                    let actual_ty = self.fb.type_of(elem);
                    if actual_ty != expected_ty {
                        return Err(LowerError::Internal(format!(
                            "aggregate ptr load elem type mismatch: layout={layout:?} idx={idx} class={:?} expected_ty={expected_ty:?} actual_ty={actual_ty:?}",
                            data.elem
                        )));
                    }
                    values.push(elem);
                }
                Ok(self
                    .fb
                    .insert_inst(AggMake::new(self.module.inst_set(), ty, values), ty))
            }
            Layout::Enum(data) => {
                self.load_enum_from_ptr(addr, memory, layout, &data, EnumLoad::Value)
            }
        }
    }

    fn load_enum_from_ptr(
        &mut self,
        addr: ValueId,
        memory: ReferentLayout,
        layout: LayoutId<'db>,
        data: &mir::runtime::EnumLayout<'db>,
        load: EnumLoad,
    ) -> Result<ValueId, LowerError> {
        if data.variants.is_empty() {
            return Err(LowerError::Internal(
                "cannot load empty enum layout from pointer".to_string(),
            ));
        }
        let ty = match load {
            EnumLoad::Value => self.module.ty_for_layout(layout)?,
            EnumLoad::Tag => self.module.enum_tag_ty(layout)?,
        };
        let tag = match memory {
            ReferentLayout::Raw(space) => self.load_scalar(addr, space, &data.tag)?,
            ReferentLayout::Object => {
                let ty = self.native_tag_ty(layout)?;
                self.fb
                    .insert_inst(Mload::new(self.module.inst_set(), addr, ty), ty)
            }
        };
        let done = self.fb.append_block();
        let invalid = self.fb.append_block();
        let mut cases = Vec::with_capacity(data.variants.len());
        let mut blocks = Vec::with_capacity(data.variants.len());
        let mut phi_args = PhiArgs::with_capacity(data.variants.len());
        let tag_ty = self.fb.type_of(tag);
        for (idx, _) in data.variants.iter().enumerate() {
            let block = self.fb.append_block();
            let key = match tag_ty {
                Type::EnumTag(_) => self.module.enum_tag_immediate(layout, idx as u16)?,
                _ => Immediate::from_i256(I256::from(idx as u64), tag_ty),
            };
            let key = self.fb.make_imm_value(key);
            cases.push((key, block));
            blocks.push(block);
        }
        self.fb.insert_inst_no_result(BrTable::new(
            self.module.inst_set(),
            tag,
            Some(invalid),
            cases,
        ));

        for (idx, block) in blocks.into_iter().enumerate() {
            self.fb.switch_to_block(block);
            let value = match load {
                EnumLoad::Tag => self
                    .fb
                    .make_imm_value(self.module.enum_tag_immediate(layout, idx as u16)?),
                EnumLoad::Value => {
                    let variant = VariantId {
                        enum_layout: layout,
                        index: idx as u16,
                    };
                    let values = data.variants[idx]
                        .fields
                        .iter()
                        .enumerate()
                        .map(|(field_idx, field)| {
                            let field_addr =
                                self.referent_variant_address(addr, memory, variant, field_idx)?;
                            self.load_memory_value(field_addr, memory, field)
                        })
                        .collect::<Result<SmallVec<[ValueId; 2]>, _>>()?;
                    self.fb.insert_inst(
                        EnumMake::new(
                            self.module.inst_set(),
                            ty,
                            self.variant_ref(variant)?,
                            values,
                        ),
                        ty,
                    )
                }
            };
            let pred = self
                .fb
                .current_block()
                .expect("enum load variant block should remain current");
            self.fb
                .insert_inst_no_result(Jump::new(self.module.inst_set(), done));
            phi_args.push((value, pred));
        }

        // A tag read from storage or raw memory can hold any value; one in an
        // object was written from a valid enum.
        self.fb.switch_to_block(invalid);
        if let ReferentLayout::Raw(_) = memory {
            let loc = self.current_panic_location(false);
            let panic = self
                .get_or_build_shared_helper(SharedHelperKind::Panic(PANIC_INVALID_ENUM_TAG, loc))?;
            self.fb
                .insert_inst_no_result(Jump::new(self.module.inst_set(), panic));
        } else {
            self.fb
                .insert_inst_no_result(Unreachable::new(self.module.inst_set()));
        }

        self.fb.switch_to_block(done);
        Ok(self
            .fb
            .insert_inst(Phi::new(self.module.inst_set(), phi_args), ty))
    }

    fn load_word(&mut self, addr: ValueId, space: AddressSpace) -> Result<ValueId, LowerError> {
        match space {
            AddressSpace::Memory => Ok(self.fb.insert_inst(
                Mload::new(self.module.inst_set(), addr, Type::I256),
                Type::I256,
            )),
            AddressSpace::Storage => Ok(self.fb.insert_inst(
                EvmSload::new(self.module.required_inst::<EvmSload>()?, addr),
                Type::I256,
            )),
            AddressSpace::Transient => Ok(self.fb.insert_inst(
                EvmTload::new(self.module.required_inst::<EvmTload>()?, addr),
                Type::I256,
            )),
            AddressSpace::Calldata => Ok(self.fb.insert_inst(
                EvmCalldataLoad::new(self.module.required_inst::<EvmCalldataLoad>()?, addr),
                Type::I256,
            )),
            AddressSpace::Code => Ok(self.fb.insert_inst(
                EvmCodeLoad::new(self.module.required_inst::<EvmCodeLoad>()?, addr),
                Type::I256,
            )),
        }
    }

    fn load_scalar(
        &mut self,
        addr: ValueId,
        space: AddressSpace,
        scalar: &ScalarClass<'db>,
    ) -> Result<ValueId, LowerError> {
        if matches!(space, AddressSpace::Memory) {
            if self.module.is_native_target() {
                let ty = self.native_memory_ty(&RuntimeClass::Scalar(scalar.clone()))?;
                return Ok(self
                    .fb
                    .insert_inst(Mload::new(self.module.inst_set(), addr, ty), ty));
            }
            let width = scalar_raw_memory_size_bytes(Target::Evm, scalar);
            if width < 32 {
                let len = self.index_value(width);
                let value = self.fb.insert_inst(
                    EvmMloadBytes::new(self.module.required_inst::<EvmMloadBytes>()?, addr, len),
                    Type::I256,
                );
                return self.cast_scalar_with_signedness(
                    value,
                    scalar_ty(scalar),
                    scalar.is_signed_int(),
                );
            }
        }
        let word = self.load_word(addr, space)?;
        let value = if space.is_byte_addressed() {
            let width = scalar_raw_memory_size_bytes(Target::Evm, scalar);
            if width < 32 {
                let shift = self.index_value((32 - width) * 8);
                self.fb
                    .insert_inst(Shr::new(self.module.inst_set(), shift, word), Type::I256)
            } else {
                word
            }
        } else {
            word
        };
        self.cast_scalar_with_signedness(value, scalar_ty(scalar), scalar.is_signed_int())
    }

    fn store_to_ptr(
        &mut self,
        addr: ValueId,
        space: AddressSpace,
        class: &RuntimeClass<'db>,
        src: ValueId,
    ) -> Result<(), LowerError> {
        let native_memory = self.module.is_native_target() && matches!(space, AddressSpace::Memory);
        let value = match class {
            RuntimeClass::Scalar(scalar) => {
                let ty = if native_memory {
                    self.native_memory_ty(class)?
                } else {
                    scalar_word_ty(scalar)
                };
                let value = self.cast_scalar_with_signedness(src, ty, scalar.is_signed_int())?;
                match scalar.repr {
                    // Storage keeps a narrow signed integer as its own bytes,
                    // like Solidity and like a packed field, not sign-extended
                    // to the whole word.
                    ScalarRepr::Int { bits, signed: true }
                        if bits < 256
                            && matches!(space, AddressSpace::Storage | AddressSpace::Transient) =>
                    {
                        let mask = self.fb.make_imm_value(lane_mask(
                            StorageLane {
                                byte_offset: 0,
                                byte_width: u32::from(bits / 8),
                            },
                            false,
                        ));
                        Ok(self
                            .fb
                            .insert_inst(And::new(self.module.inst_set(), value, mask), Type::I256))
                    }
                    _ => Ok(value),
                }
            }
            RuntimeClass::Ref {
                kind:
                    RefKind::Provider {
                        space:
                            AddressSpace::Storage
                            | AddressSpace::Transient
                            | AddressSpace::Calldata
                            | AddressSpace::Code,
                        ..
                    },
                ..
            }
            | RuntimeClass::RawAddr { .. }
            | RuntimeClass::Ref {
                kind: RefKind::Native,
                ..
            } => {
                let ty = if native_memory {
                    self.native_memory_ty(class)?
                } else {
                    Type::I256
                };
                self.coerce_value_to_ty(src, ty)
            }
            RuntimeClass::AggregateValue { .. } | RuntimeClass::Ref { .. } => Err(
                LowerError::Unsupported("aggregate/handle ptr stores require CopyInto".to_string()),
            ),
        }?;
        match space {
            AddressSpace::Memory => match class {
                RuntimeClass::Scalar(scalar)
                    if !native_memory && scalar_raw_memory_size_bytes(Target::Evm, scalar) < 32 =>
                {
                    self.store_memory_scalar_bytes(addr, scalar, value)?
                }
                _ => self.fb.insert_inst_no_result(Mstore::new(
                    self.module.inst_set(),
                    addr,
                    value,
                    self.fb.type_of(value),
                )),
            },
            AddressSpace::Storage => self.fb.insert_inst_no_result(EvmSstore::new(
                self.module.required_inst::<EvmSstore>()?,
                addr,
                value,
            )),
            AddressSpace::Transient => self.fb.insert_inst_no_result(EvmTstore::new(
                self.module.required_inst::<EvmTstore>()?,
                addr,
                value,
            )),
            AddressSpace::Calldata => {
                return Err(LowerError::Unsupported(
                    "storing into calldata-backed providers is not supported".to_string(),
                ));
            }
            AddressSpace::Code => {
                return Err(LowerError::Unsupported(
                    "storing into code-backed providers is not supported".to_string(),
                ));
            }
        }
        Ok(())
    }

    /// The type a native memory access of `class` moves: the value's own
    /// type, which must take as many bytes as the class's MIR layout.
    fn native_memory_ty(&mut self, class: &RuntimeClass<'db>) -> Result<Type, LowerError> {
        let ty = match class {
            RuntimeClass::Scalar(scalar) => self.module.scalar_repr_ty(scalar),
            _ => self.module.ty_for_class(class)?,
        };
        let layout_size = RuntimeMemoryLayout::raw(self.module.db).class_size(class)?;
        let size =
            self.fb.module_builder.ctx.size_of(ty).map_err(|err| {
                LowerError::Internal(format!("`{ty:?}` has no native size: {err:?}"))
            })?;
        if size as u64 != layout_size {
            return Err(LowerError::Internal(format!(
                "a native memory access of `{class:?}` moves {size} bytes, but its layout has {layout_size}"
            )));
        }
        Ok(ty)
    }

    fn store_memory_scalar_bytes(
        &mut self,
        addr: ValueId,
        scalar: &ScalarClass<'db>,
        value: ValueId,
    ) -> Result<(), LowerError> {
        let width = scalar_raw_memory_size_bytes(Target::Evm, scalar);
        for byte_idx in 0..width {
            let shift = (width - 1 - byte_idx) * 8;
            let shifted = if shift == 0 {
                value
            } else {
                let shift = self.index_value(shift);
                self.fb
                    .insert_inst(Shr::new(self.module.inst_set(), shift, value), Type::I256)
            };
            let byte = self.cast_scalar(shifted, Type::I8)?;
            let byte_addr = self.offset_address_unscaled(addr, byte_idx)?;
            self.fb.insert_inst_no_result(EvmMstore8::new(
                self.module.required_inst::<EvmMstore8>()?,
                byte_addr,
                byte,
            ));
        }
        Ok(())
    }

    fn extract_aggregate_field(
        &mut self,
        value: ValueId,
        idx: usize,
        class: &RuntimeClass<'db>,
    ) -> Result<ValueId, LowerError> {
        let idx = self.index_value(idx as u64);
        self.fb
            .insert_inst(
                ExtractValue::new(self.module.inst_set(), value, idx),
                self.module.ty_for_class(class)?,
            )
            .pipe(Ok)
    }

    fn make_aggregate_value(
        &mut self,
        layout: LayoutId<'db>,
        fields: &[RLocalId],
    ) -> Result<ValueId, LowerError> {
        match layout.data(self.module.db) {
            Layout::Struct(data) => {
                if data.fields.len() != fields.len() {
                    return Err(LowerError::Internal(format!(
                        "aggregate make field count mismatch: layout={layout:?} expected={} actual={}",
                        data.fields.len(),
                        fields.len()
                    )));
                }
                let ty = self.module.ty_for_layout(layout)?;
                let values = fields
                    .iter()
                    .zip(data.fields.iter())
                    .map(|(field, class)| self.aggregate_make_field_value(*field, class))
                    .collect::<Result<_, _>>()?;
                Ok(self
                    .fb
                    .insert_inst(AggMake::new(self.module.inst_set(), ty, values), ty))
            }
            Layout::Array(data) => {
                if data.len as usize != fields.len() {
                    return Err(LowerError::Internal(format!(
                        "aggregate make element count mismatch: layout={layout:?} expected={} actual={}",
                        data.len,
                        fields.len()
                    )));
                }
                let ty = self.module.ty_for_layout(layout)?;
                let values = fields
                    .iter()
                    .map(|field| self.aggregate_make_field_value(*field, &data.elem))
                    .collect::<Result<_, _>>()?;
                Ok(self
                    .fb
                    .insert_inst(AggMake::new(self.module.inst_set(), ty, values), ty))
            }
            Layout::Enum(_) => Err(LowerError::Internal(
                "aggregate make should not build enum layouts".to_string(),
            )),
        }
    }

    fn aggregate_make_field_value(
        &mut self,
        field: RLocalId,
        class: &RuntimeClass<'db>,
    ) -> Result<ValueId, LowerError> {
        // An erased field has no runtime value to read.
        if self.body.value_class(field).is_none() {
            return self.unread_value(class);
        }
        let ty = self.module.ty_for_class(class)?;
        let value = self.local_value(field)?;
        self.coerce_value_to_ty(value, ty)
    }

    /// A value of `class` where nothing reads it, as for a MIR placeholder:
    /// the zero value of `class`'s lowered Sonatina type.
    fn unread_value(&mut self, class: &RuntimeClass<'db>) -> Result<ValueId, LowerError> {
        let ty = self.module.ty_for_class(class)?;
        Ok(zero_for_type(&mut self.fb, ty))
    }

    fn retype_value_for_class(
        &mut self,
        value: ValueId,
        source: &RuntimeClass<'db>,
        target: &RuntimeClass<'db>,
    ) -> Result<ValueId, LowerError> {
        if source == target {
            return Ok(value);
        }
        if !source.shares_runtime_rep_with(self.module.db, target) {
            return Err(LowerError::Internal(format!(
                "cannot retype value between different runtime representations: source={source:?} target={target:?}"
            )));
        }
        match (source, target) {
            (
                RuntimeClass::AggregateValue {
                    layout: source_layout,
                },
                RuntimeClass::AggregateValue {
                    layout: target_layout,
                },
            ) => self.retype_aggregate_value(value, *source_layout, *target_layout),
            (
                RuntimeClass::Scalar(_) | RuntimeClass::RawAddr { .. },
                RuntimeClass::Scalar(_) | RuntimeClass::RawAddr { .. },
            ) => {
                let ty = self.module.ty_for_class(target)?;
                self.coerce_value_to_ty(value, ty)
            }
            (RuntimeClass::Ref { .. }, RuntimeClass::Ref { .. }) => {
                let target_ty = self.module.ty_for_class(target)?;
                if self.fb.type_of(value) == target_ty {
                    Ok(value)
                } else {
                    Err(LowerError::Internal(format!(
                        "reference retyping is not representable in Sonatina IR: source={source:?} target={target:?}"
                    )))
                }
            }
            _ => Err(LowerError::Internal(format!(
                "unsupported runtime class retype: source={source:?} target={target:?}"
            ))),
        }
    }

    fn retype_aggregate_value(
        &mut self,
        value: ValueId,
        source_layout: LayoutId<'db>,
        target_layout: LayoutId<'db>,
    ) -> Result<ValueId, LowerError> {
        let target_ty = self.module.ty_for_layout(target_layout)?;
        if source_layout == target_layout || self.fb.type_of(value) == target_ty {
            return Ok(value);
        }
        match (
            source_layout.data(self.module.db),
            target_layout.data(self.module.db),
        ) {
            (Layout::Struct(source), Layout::Struct(target)) => {
                if source.fields.len() != target.fields.len() {
                    return Err(LowerError::Internal(format!(
                        "struct retype field count mismatch: source={source_layout:?} target={target_layout:?}"
                    )));
                }
                let fields = source
                    .fields
                    .iter()
                    .zip(target.fields.iter())
                    .enumerate()
                    .map(|(idx, (source_field, target_field))| {
                        let field = self.extract_aggregate_field(value, idx, source_field)?;
                        self.retype_value_for_class(field, source_field, target_field)
                    })
                    .collect::<Result<_, _>>()?;
                Ok(self.fb.insert_inst(
                    AggMake::new(self.module.inst_set(), target_ty, fields),
                    target_ty,
                ))
            }
            (Layout::Array(source), Layout::Array(target)) => {
                if source.len != target.len {
                    return Err(LowerError::Internal(format!(
                        "array retype length mismatch: source={source_layout:?} target={target_layout:?}"
                    )));
                }
                let elems = (0..source.len as usize)
                    .map(|idx| {
                        let elem = self.extract_aggregate_field(value, idx, &source.elem)?;
                        self.retype_value_for_class(elem, &source.elem, &target.elem)
                    })
                    .collect::<Result<_, _>>()?;
                Ok(self.fb.insert_inst(
                    AggMake::new(self.module.inst_set(), target_ty, elems),
                    target_ty,
                ))
            }
            (Layout::Enum(source), Layout::Enum(target)) => {
                self.retype_enum_value(value, source_layout, &source, target_layout, &target)
            }
            _ => Err(LowerError::Internal(format!(
                "aggregate retype shape mismatch: source={source_layout:?} target={target_layout:?}"
            ))),
        }
    }

    fn retype_enum_value(
        &mut self,
        value: ValueId,
        source_layout: LayoutId<'db>,
        source: &mir::runtime::EnumLayout<'db>,
        target_layout: LayoutId<'db>,
        target: &mir::runtime::EnumLayout<'db>,
    ) -> Result<ValueId, LowerError> {
        if source.variants.is_empty() {
            return Err(LowerError::Internal(
                "cannot retype empty enum layout".to_string(),
            ));
        }
        if source.variants.len() != target.variants.len() {
            return Err(LowerError::Internal(format!(
                "enum retype variant count mismatch: source={source_layout:?} target={target_layout:?}"
            )));
        }
        let target_ty = self.module.ty_for_layout(target_layout)?;
        let source_ty = self.module.ty_for_layout(source_layout)?;
        if source_ty == target_ty {
            return Ok(value);
        }

        self.fb
            .current_block()
            .expect("enum retype requires a current block");
        let tag = self.fb.insert_inst(
            EnumTag::new(self.module.inst_set(), value),
            self.module.enum_tag_ty(source_layout)?,
        );
        let done = self.fb.append_block();
        let invalid = self.fb.append_block();
        let mut cases = Vec::with_capacity(source.variants.len());
        let mut blocks = Vec::with_capacity(source.variants.len());
        for (idx, _) in source.variants.iter().enumerate() {
            let block = self.fb.append_block();
            cases.push((
                self.fb
                    .make_imm_value(self.module.enum_tag_immediate(source_layout, idx as u16)?),
                block,
            ));
            blocks.push(block);
        }
        self.fb.insert_inst_no_result(BrTable::new(
            self.module.inst_set(),
            tag,
            Some(invalid),
            cases,
        ));

        let mut phi_args = PhiArgs::with_capacity(blocks.len());
        for (idx, block) in blocks.into_iter().enumerate() {
            let source_fields = source.variants[idx].fields.as_ref();
            let target_fields = target.variants[idx].fields.as_ref();
            if source_fields.len() != target_fields.len() {
                return Err(LowerError::Internal(format!(
                    "enum retype field count mismatch: source={source_layout:?} target={target_layout:?} variant={idx}"
                )));
            }
            self.fb.switch_to_block(block);
            let source_variant = VariantId {
                enum_layout: source_layout,
                index: idx as u16,
            };
            let target_variant = VariantId {
                enum_layout: target_layout,
                index: idx as u16,
            };
            self.fb.insert_inst_no_result(EnumAssertVariant::new(
                self.module.inst_set(),
                value,
                self.variant_ref(source_variant)?,
            ));
            let mut fields = SmallVec::<[ValueId; 2]>::new();
            for (field_idx, (source_field, target_field)) in
                source_fields.iter().zip(target_fields.iter()).enumerate()
            {
                let field_idx = self.index_value(field_idx as u64);
                let field = self.fb.insert_inst(
                    EnumExtract::new(
                        self.module.inst_set(),
                        value,
                        self.variant_ref(source_variant)?,
                        field_idx,
                    ),
                    self.module.ty_for_class(source_field)?,
                );
                fields.push(self.retype_value_for_class(field, source_field, target_field)?);
            }
            let retyped = self.fb.insert_inst(
                EnumMake::new(
                    self.module.inst_set(),
                    target_ty,
                    self.variant_ref(target_variant)?,
                    fields,
                ),
                target_ty,
            );
            let pred = self
                .fb
                .current_block()
                .expect("enum retype variant block should remain current");
            self.fb
                .insert_inst_no_result(Jump::new(self.module.inst_set(), done));
            phi_args.push((retyped, pred));
        }

        self.fb.switch_to_block(invalid);
        self.fb
            .insert_inst_no_result(Unreachable::new(self.module.inst_set()));

        self.fb.switch_to_block(done);
        Ok(self
            .fb
            .insert_inst(Phi::new(self.module.inst_set(), phi_args), target_ty))
    }

    fn cast_scalar(&mut self, value: ValueId, ty: Type) -> Result<ValueId, LowerError> {
        self.cast_scalar_with_signedness(value, ty, false)
    }

    fn cast_scalar_with_signedness(
        &mut self,
        value: ValueId,
        ty: Type,
        signed: bool,
    ) -> Result<ValueId, LowerError> {
        if self.fb.type_of(value) == ty {
            return Ok(value);
        }
        if ty == Type::I1 {
            return Ok(condition_to_i1(&mut self.fb, value, self.module.inst_set()));
        }
        let is = self.module.inst_set();
        Ok(cast_int_value(&mut self.fb, is, value, ty, signed))
    }

    fn coerce_to_dst(
        &mut self,
        value: ValueId,
        dst: Option<RLocalId>,
    ) -> Result<ValueId, LowerError> {
        let Some(dst) = dst else {
            return Ok(value);
        };
        if self.body.value_class(dst).is_none() {
            return Ok(value);
        }
        let ty = self.local_ty(dst)?;
        self.coerce_value_to_ty(value, ty)
    }

    fn coerce_value_to_ty(&mut self, value: ValueId, ty: Type) -> Result<ValueId, LowerError> {
        let from = self.fb.type_of(value);
        if from == ty {
            return Ok(value);
        }

        let type_is_ref = |ty: Type| {
            matches!(
                ty.resolve_compound(&self.fb.module_builder.ctx),
                Some(CompoundType::ObjRef(_) | CompoundType::ConstRef(_))
            )
        };
        if type_is_ref(from) || type_is_ref(ty) {
            return Err(LowerError::Internal(format!(
                "cannot coerce reference value from {from:?} to {ty:?}"
            )));
        }

        let from_ptr = from.is_pointer(&self.fb.module_builder.ctx);
        let to_ptr = ty.is_pointer(&self.fb.module_builder.ctx);
        if !from_ptr && !to_ptr && (!from.is_integral() || !ty.is_integral()) {
            return Err(LowerError::Internal(format!(
                "cannot coerce non-scalar value from {from:?} to {ty:?}"
            )));
        }
        Ok(match (from_ptr, to_ptr) {
            (true, false) => {
                if !ty.is_integral() {
                    return Err(LowerError::Internal(format!(
                        "cannot coerce pointer value from {from:?} to non-integral {ty:?}"
                    )));
                }
                self.fb
                    .insert_inst(PtrToInt::new(self.module.inst_set(), value, ty), ty)
            }
            (false, true) => {
                if !from.is_integral() {
                    return Err(LowerError::Internal(format!(
                        "cannot coerce non-integral value from {from:?} to pointer {ty:?}"
                    )));
                }
                self.fb
                    .insert_inst(IntToPtr::new(self.module.inst_set(), value, ty), ty)
            }
            (true, true) => self
                .fb
                .insert_inst(Bitcast::new(self.module.inst_set(), value, ty), ty),
            (false, false) => self.cast_scalar(value, ty)?,
        })
    }

    fn lower_unary(
        &mut self,
        op: UnOp,
        value: ValueId,
        result: &RuntimeClass<'db>,
    ) -> Result<ValueId, LowerError> {
        let ty = self.module.ty_for_class(result)?;
        Ok(match op {
            UnOp::Not => {
                let value = condition_to_i1(&mut self.fb, value, self.module.inst_set());
                self.fb
                    .insert_inst(IsZero::new(self.module.inst_set(), value), Type::I1)
            }
            UnOp::Minus => {
                let value = self.cast_scalar(value, ty)?;
                // EVM has no native neg instruction. Keep wrapping negation in
                // the supported arithmetic set, including signed MIN values.
                let zero = self.fb.make_imm_value(Immediate::zero(ty));
                self.fb
                    .insert_inst(Sub::new(self.module.inst_set(), zero, value), ty)
            }
            UnOp::BitNot => {
                let value = self.cast_scalar(value, ty)?;
                self.fb
                    .insert_inst(Not::new(self.module.inst_set(), value), ty)
            }
            UnOp::Plus | UnOp::Mut | UnOp::MaybeMut | UnOp::Ref | UnOp::Deref => value,
        })
    }

    fn lower_binary(
        &mut self,
        op: BinOp,
        lhs: ValueId,
        rhs: ValueId,
        operand: &RuntimeClass<'db>,
    ) -> Result<ValueId, LowerError> {
        Ok(match op {
            BinOp::Arith(op) => {
                let ty = self.module.ty_for_class(operand)?;
                let lhs = self.cast_scalar(lhs, ty)?;
                let rhs = self.cast_scalar(rhs, ty)?;
                let checked = matches!(
                    op,
                    ArithBinOp::Add
                        | ArithBinOp::Sub
                        | ArithBinOp::Mul
                        | ArithBinOp::Div
                        | ArithBinOp::Rem
                );
                self.lower_arith(op, checked, lhs, rhs, ty, operand.is_signed_scalar())?
            }
            BinOp::Comp(op) => self.lower_comp(op, lhs, rhs, operand)?,
            BinOp::Logical(op) => match op {
                LogicalBinOp::And => {
                    let lhs = condition_to_i1(&mut self.fb, lhs, self.module.inst_set());
                    let rhs = condition_to_i1(&mut self.fb, rhs, self.module.inst_set());
                    self.fb
                        .insert_inst(And::new(self.module.inst_set(), lhs, rhs), Type::I1)
                }
                LogicalBinOp::Or => {
                    let lhs = condition_to_i1(&mut self.fb, lhs, self.module.inst_set());
                    let rhs = condition_to_i1(&mut self.fb, rhs, self.module.inst_set());
                    self.fb
                        .insert_inst(Or::new(self.module.inst_set(), lhs, rhs), Type::I1)
                }
            },
            BinOp::Index => {
                return Err(LowerError::Unsupported(
                    "index should not appear as a runtime binary op".to_string(),
                ));
            }
        })
    }

    /// The single arithmetic lowering. `checked` selects overflow reverts for
    /// Add/Sub/Mul/Div/Pow; shift and bitwise ops ignore it. Division and
    /// remainder by zero revert with `Panic(0x12)` either way. Operands must
    /// already be cast to `ty`.
    fn lower_arith(
        &mut self,
        op: ArithBinOp,
        checked: bool,
        lhs: ValueId,
        rhs: ValueId,
        ty: Type,
        signed: bool,
    ) -> Result<ValueId, LowerError> {
        Ok(match op {
            ArithBinOp::Add if checked => {
                let [raw, overflow] = if signed {
                    self.fb.insert_saddo(lhs, rhs)
                } else {
                    self.fb.insert_uaddo(lhs, rhs)
                };
                self.emit_panic_revert(overflow, PANIC_OVERFLOW)?;
                raw
            }
            ArithBinOp::Add => self
                .fb
                .insert_inst(Add::new(self.module.inst_set(), lhs, rhs), ty),
            ArithBinOp::Sub if checked => {
                let [raw, overflow] = if signed {
                    self.fb.insert_ssubo(lhs, rhs)
                } else {
                    self.fb.insert_usubo(lhs, rhs)
                };
                self.emit_panic_revert(overflow, PANIC_OVERFLOW)?;
                raw
            }
            ArithBinOp::Sub => self
                .fb
                .insert_inst(Sub::new(self.module.inst_set(), lhs, rhs), ty),
            ArithBinOp::Mul if checked => {
                let [raw, overflow] = if signed {
                    self.fb.insert_smulo(lhs, rhs)
                } else {
                    self.fb.insert_umulo(lhs, rhs)
                };
                self.emit_panic_revert(overflow, PANIC_OVERFLOW)?;
                raw
            }
            ArithBinOp::Mul => self
                .fb
                .insert_inst(Mul::new(self.module.inst_set(), lhs, rhs), ty),
            ArithBinOp::Div => {
                self.emit_division_by_zero_revert(rhs, ty)?;
                if checked && !self.module.is_native_target() {
                    let [raw, overflow] = if signed {
                        self.fb.insert_evm_sdivo(lhs, rhs)
                    } else {
                        self.fb.insert_evm_udivo(lhs, rhs)
                    };
                    self.emit_panic_revert(overflow, PANIC_OVERFLOW)?;
                    raw
                } else {
                    if checked && signed {
                        self.emit_signed_div_overflow_revert(lhs, rhs, ty)?;
                    }
                    self.lower_unchecked_div(lhs, rhs, ty, signed)?
                }
            }
            ArithBinOp::Rem => {
                self.emit_division_by_zero_revert(rhs, ty)?;
                self.lower_unchecked_rem(lhs, rhs, ty, signed)?
            }
            ArithBinOp::Pow if checked || self.module.is_native_target() => {
                self.lower_pow(lhs, rhs, ty, signed, checked)?
            }
            ArithBinOp::Pow => self.fb.insert_inst(
                EvmExp::new(self.module.required_inst::<EvmExp>()?, lhs, rhs),
                ty,
            ),
            ArithBinOp::LShift => self
                .fb
                .insert_inst(Shl::new(self.module.inst_set(), rhs, lhs), ty),
            ArithBinOp::RShift => {
                if signed {
                    self.fb
                        .insert_inst(Sar::new(self.module.inst_set(), rhs, lhs), ty)
                } else {
                    self.fb
                        .insert_inst(Shr::new(self.module.inst_set(), rhs, lhs), ty)
                }
            }
            ArithBinOp::BitOr => self
                .fb
                .insert_inst(Or::new(self.module.inst_set(), lhs, rhs), ty),
            ArithBinOp::BitXor => self
                .fb
                .insert_inst(Xor::new(self.module.inst_set(), lhs, rhs), ty),
            ArithBinOp::BitAnd => self
                .fb
                .insert_inst(And::new(self.module.inst_set(), lhs, rhs), ty),
            ArithBinOp::Range => {
                return Err(LowerError::Unsupported(
                    "range is not a runtime arithmetic op".to_string(),
                ));
            }
        })
    }

    fn lower_pow(
        &mut self,
        base: ValueId,
        exp: ValueId,
        ty: Type,
        signed: bool,
        checked: bool,
    ) -> Result<ValueId, LowerError> {
        let zero = self.fb.make_imm_value(Immediate::zero(ty));
        let one = self.fb.make_imm_value(Immediate::one(ty));
        if checked && signed {
            let negative = self
                .fb
                .insert_inst(Slt::new(self.module.inst_set(), exp, zero), Type::I1);
            self.emit_empty_revert(negative)?;
        }

        // A constant base greater than one has monotonically growing powers. On
        // the EVM, bound the exponent once and use EXP instead of a checked
        // multiplication loop. Native targets and negative bases keep the loop.
        if checked
            && !self.module.is_native_target()
            && let Value::Immediate { imm, .. } = self.fb.func.dfg.value(base)
            && (!signed || !imm.is_negative())
        {
            let constant = *imm;
            if constant != Immediate::zero(ty) && constant != Immediate::one(ty) {
                let mut power = Immediate::one(ty);
                let mut limit = 0u64;
                loop {
                    let (next, overflow) = if signed {
                        power.overflowing_smul(constant)
                    } else {
                        power.overflowing_umul(constant)
                    };
                    if overflow {
                        break;
                    }
                    power = next;
                    limit += 1;
                }
                let limit = self
                    .fb
                    .make_imm_value(Immediate::from_i256(I256::from(limit), ty));
                let overflow = self
                    .fb
                    .insert_inst(Gt::new(self.module.inst_set(), exp, limit), Type::I1);
                self.emit_panic_revert(overflow, PANIC_OVERFLOW)?;
            }
            return Ok(self.fb.insert_inst(
                EvmExp::new(self.module.required_inst::<EvmExp>()?, base, exp),
                ty,
            ));
        }

        // Preserve small constant exponents before expanding power into a loop.
        // At most two checked multiplications suffice for exponents up to four;
        // unlike general unrolling this does not duplicate a long multiply chain.
        if let Value::Immediate { imm, .. } = self.fb.func.dfg.value(exp)
            && let Some(exponent) = immediate_to_u64_index(*imm)
            && exponent <= 4
        {
            return match exponent {
                0 => Ok(one),
                1 => Ok(base),
                _ => {
                    let square =
                        self.lower_arith(ArithBinOp::Mul, checked, base, base, ty, signed)?;
                    match exponent {
                        2 => Ok(square),
                        3 => self.lower_arith(ArithBinOp::Mul, checked, square, base, ty, signed),
                        4 => self.lower_arith(ArithBinOp::Mul, checked, square, square, ty, signed),
                        _ => unreachable!(),
                    }
                }
            };
        }

        let entry = self
            .fb
            .current_block()
            .expect("pow requires a current block");
        let header = self.fb.append_block();
        let test_bit = self.fb.append_block();
        let multiply = self.fb.append_block();
        let advance = self.fb.append_block();
        let square = self.fb.append_block();
        let done = self.fb.append_block();
        self.fb
            .insert_inst_no_result(Jump::new(self.module.inst_set(), header));
        self.fb.switch_to_block(header);
        let result = self.fb.insert_inst(
            Phi::new(self.module.inst_set(), smallvec![(one, entry)]),
            ty,
        );
        let factor = self.fb.insert_inst(
            Phi::new(self.module.inst_set(), smallvec![(base, entry)]),
            ty,
        );
        let remaining = self.fb.insert_inst(
            Phi::new(self.module.inst_set(), smallvec![(exp, entry)]),
            ty,
        );
        let done_cond = self
            .fb
            .insert_inst(IsZero::new(self.module.inst_set(), remaining), Type::I1);
        self.fb
            .insert_inst_no_result(Br::new(self.module.inst_set(), done_cond, done, test_bit));

        // Exponentiation by squaring consumes one exponent bit per iteration.
        // Unchecked signed exponents use their unsigned bit pattern, as in CTFE.
        self.fb.switch_to_block(test_bit);
        let bit = self
            .fb
            .insert_inst(And::new(self.module.inst_set(), remaining, one), ty);
        let even = self
            .fb
            .insert_inst(IsZero::new(self.module.inst_set(), bit), Type::I1);
        self.fb
            .insert_inst_no_result(Br::new(self.module.inst_set(), even, advance, multiply));

        self.fb.switch_to_block(multiply);
        let product = self.lower_arith(ArithBinOp::Mul, checked, result, factor, ty, signed)?;
        let multiply_exit = self
            .fb
            .current_block()
            .expect("pow multiply requires a block");
        self.fb
            .insert_inst_no_result(Jump::new(self.module.inst_set(), advance));

        self.fb.switch_to_block(advance);
        let next_result = self.fb.insert_inst(
            Phi::new(
                self.module.inst_set(),
                smallvec![(result, test_bit), (product, multiply_exit)],
            ),
            ty,
        );
        let next_exp = self
            .fb
            .insert_inst(Shr::new(self.module.inst_set(), one, remaining), ty);
        let finished = self
            .fb
            .insert_inst(IsZero::new(self.module.inst_set(), next_exp), Type::I1);
        self.fb
            .insert_inst_no_result(Br::new(self.module.inst_set(), finished, done, square));

        // A final unused square could overflow even when the result fits.
        self.fb.switch_to_block(square);
        let next_factor = self.lower_arith(ArithBinOp::Mul, checked, factor, factor, ty, signed)?;
        let loop_back = self
            .fb
            .current_block()
            .expect("pow square requires a block");
        self.fb.append_phi_arg(result, next_result, loop_back);
        self.fb.append_phi_arg(factor, next_factor, loop_back);
        self.fb.append_phi_arg(remaining, next_exp, loop_back);
        self.fb
            .insert_inst_no_result(Jump::new(self.module.inst_set(), header));

        self.fb.switch_to_block(done);
        Ok(self.fb.insert_inst(
            Phi::new(
                self.module.inst_set(),
                smallvec![(result, header), (next_result, advance)],
            ),
            ty,
        ))
    }

    fn lower_comp(
        &mut self,
        op: CompBinOp,
        lhs: ValueId,
        rhs: ValueId,
        operand: &RuntimeClass<'db>,
    ) -> Result<ValueId, LowerError> {
        let ty = self.module.ty_for_class(operand)?;
        let (lhs, rhs) = if ty.is_pointer(&self.fb.module_builder.ctx) {
            // Pointers compare as their addresses.
            let address = self.module.address_int_ty(AddressSpace::Memory);
            (
                self.coerce_value_to_ty(lhs, address)?,
                self.coerce_value_to_ty(rhs, address)?,
            )
        } else {
            (self.cast_scalar(lhs, ty)?, self.cast_scalar(rhs, ty)?)
        };
        let signed = operand.is_signed_scalar();
        Ok(match op {
            CompBinOp::Eq => self
                .fb
                .insert_inst(Eq::new(self.module.inst_set(), lhs, rhs), Type::I1),
            CompBinOp::NotEq => {
                let eq = self
                    .fb
                    .insert_inst(Eq::new(self.module.inst_set(), lhs, rhs), Type::I1);
                self.fb
                    .insert_inst(IsZero::new(self.module.inst_set(), eq), Type::I1)
            }
            CompBinOp::Lt => {
                if signed {
                    self.fb
                        .insert_inst(Slt::new(self.module.inst_set(), lhs, rhs), Type::I1)
                } else {
                    self.fb
                        .insert_inst(Lt::new(self.module.inst_set(), lhs, rhs), Type::I1)
                }
            }
            CompBinOp::LtEq => {
                let gt = if signed {
                    self.fb
                        .insert_inst(Slt::new(self.module.inst_set(), rhs, lhs), Type::I1)
                } else {
                    self.fb
                        .insert_inst(Gt::new(self.module.inst_set(), lhs, rhs), Type::I1)
                };
                self.fb
                    .insert_inst(IsZero::new(self.module.inst_set(), gt), Type::I1)
            }
            CompBinOp::Gt => {
                if signed {
                    self.fb
                        .insert_inst(Slt::new(self.module.inst_set(), rhs, lhs), Type::I1)
                } else {
                    self.fb
                        .insert_inst(Gt::new(self.module.inst_set(), lhs, rhs), Type::I1)
                }
            }
            CompBinOp::GtEq => {
                let lt = if signed {
                    self.fb
                        .insert_inst(Slt::new(self.module.inst_set(), lhs, rhs), Type::I1)
                } else {
                    self.fb
                        .insert_inst(Lt::new(self.module.inst_set(), lhs, rhs), Type::I1)
                };
                self.fb
                    .insert_inst(IsZero::new(self.module.inst_set(), lt), Type::I1)
            }
        })
    }

    fn get_or_build_shared_helper(
        &mut self,
        kind: SharedHelperKind,
    ) -> Result<BlockId, LowerError> {
        if let Some(&block) = self.shared_helper_blocks.get(&kind) {
            self.request_shared_helper(block);
            return Ok(block);
        }
        let block = self.build_shared_helper(|this| {
            let block = this.fb.append_block();
            let current = this
                .fb
                .current_block()
                .expect("shared helper requires current block");
            this.fb.switch_to_block(block);
            match kind {
                SharedHelperKind::EmptyRevert(loc) => this.insert_empty_revert_at(loc)?,
                SharedHelperKind::Panic(code, loc) => {
                    let code = this.fb.make_imm_value(I256::from(code));
                    this.insert_panic_revert_at(code, loc)?;
                }
            }
            this.fb.switch_to_block(current);
            Ok(block)
        })?;
        let replaced = self.shared_helper_blocks.insert(kind, block);
        debug_assert!(replaced.is_none(), "shared helper was registered twice");
        Ok(block)
    }

    fn current_panic_location(&mut self, for_trap: bool) -> Option<PanicLocation> {
        let active = if for_trap {
            self.module.panics.reports_trap_location()
        } else {
            self.module.panics.reports_location()
        };
        if !active {
            return None;
        }
        let db = self.module.db;
        let semantic = self.body.owner.key(db).semantic(db)?;
        let body = semantic.key(db).owner(db).body(db)?;
        let span = match self.current_origin {
            SemOrigin::Expr(expr) => LazyExprSpan::new(body, expr).resolve(db)?,
            SemOrigin::Stmt(stmt) => LazyStmtSpan::new(body, stmt).resolve(db)?,
            SemOrigin::Synthetic | SemOrigin::Body(_) | SemOrigin::Pat(_) => return None,
        };
        if matches!(span.kind, SpanKind::NotFound) {
            return None;
        }
        let (line, col) = self
            .module
            .line_col_for_byte(span.file, span.range.start().into());
        let file = self.module.panic_file_display(span.file);
        let formatted = format!("{file}:{line}:{col}");
        let gv = self.module.const_bytes_global(formatted.as_bytes());
        Some(PanicLocation {
            gv,
            len: formatted.len(),
        })
    }

    fn panic_location_args(&mut self, loc: Option<PanicLocation>) -> [ValueId; 2] {
        let ptr_ty = self.fb.module_builder.ctx.type_layout.pointer_repl();
        match loc {
            Some(PanicLocation { gv, len }) => {
                let ptr = self.fb.insert_inst(
                    SymAddr::new(self.module.inst_set(), SymbolRef::Global(gv)),
                    ptr_ty,
                );
                let len = self.fb.make_imm_value(len as i64);
                [ptr, len]
            }
            None => {
                let null = self.fb.make_imm_value(Immediate::zero(ptr_ty));
                let zero = self.fb.make_imm_value(0i64);
                [null, zero]
            }
        }
    }

    /// Ends the block at a revert without data.
    fn insert_empty_revert_at(&mut self, loc: Option<PanicLocation>) -> Result<(), LowerError> {
        let inst_set = self.module.inst_set();
        if let Some(has_revert) = EvmRevert::belongs_to(inst_set) {
            let zero = zero_for_type(&mut self.fb, Type::I256);
            self.fb
                .insert_inst_no_result(EvmRevert::new(has_revert, zero, zero));
            Ok(())
        } else if self.module.panics.reports_location() {
            let zero = self.fb.make_imm_value(0i64);
            let [loc_ptr, loc_len] = self.panic_location_args(loc);
            self.insert_native_panic(NativePanic::Revert, &[zero, zero, loc_ptr, loc_len])
        } else {
            let zero = self.fb.make_imm_value(0i64);
            self.insert_native_panic(NativePanic::Revert, &[zero, zero])
        }
    }

    /// Ends the block at a revert with Solidity `Panic(code)` data for the
    /// word `code`. On the EVM, the data is in scratch memory at 0. Native code
    /// that passes revert data to the host passes that of a constant code from
    /// a constant global, so the check that panics allocates nothing and makes
    /// a call of two arguments.
    fn insert_panic_revert_at(
        &mut self,
        code: ValueId,
        loc: Option<PanicLocation>,
    ) -> Result<(), LowerError> {
        let Some(has_revert) = EvmRevert::belongs_to(self.module.inst_set()) else {
            if self.module.panics.reverts_to_host()
                && let Value::Immediate { imm, .. } = self.fb.func.dfg.value(code)
            {
                let word = imm.as_i256().to_u256();
                let mut data = [0; 36];
                data[..4].copy_from_slice(&PANIC_SELECTOR);
                for (index, byte) in data[4..].iter_mut().rev().enumerate() {
                    *byte = word.byte(index);
                }
                let gv = self.module.const_bytes_global(&data);
                let address = self.fb.insert_inst(
                    SymAddr::new(self.module.inst_set(), SymbolRef::Global(gv)),
                    self.fb.module_builder.ctx.type_layout.pointer_repl(),
                );
                let len = self.fb.make_imm_value(data.len() as i64);
                return self.insert_native_panic(NativePanic::Revert, &[address, len]);
            }
            if self.module.panics.reports_location() {
                let [loc_ptr, loc_len] = self.panic_location_args(loc);
                return self.insert_native_panic(NativePanic::Code, &[code, loc_ptr, loc_len]);
            }
            return self.insert_native_panic(NativePanic::Code, &[code]);
        };
        let zero = self.fb.make_imm_value(I256::zero());
        let selector = self.fb.make_imm_value(panic_selector_immediate());
        let code_offset = self.fb.make_imm_value(I256::from(4u64));
        let len = self.fb.make_imm_value(I256::from(36u64));
        self.fb.insert_inst_no_result(Mstore::new(
            self.module.inst_set(),
            zero,
            selector,
            Type::I256,
        ));
        self.fb.insert_inst_no_result(Mstore::new(
            self.module.inst_set(),
            code_offset,
            code,
            Type::I256,
        ));
        self.fb
            .insert_inst_no_result(EvmRevert::new(has_revert, zero, len));
        Ok(())
    }

    /// Ends the block at a native panic through the `core::rt` function the
    /// module panics through, or at a trap when the module traps.
    fn insert_native_panic(
        &mut self,
        panic: NativePanic,
        args: &[ValueId],
    ) -> Result<(), LowerError> {
        if let Some(func) = self.module.panics.function(panic) {
            self.call_native_runtime(func, args)?;
        }
        self.fb
            .insert_inst_no_result(Unreachable::new(self.module.inst_set()));
        Ok(())
    }

    /// Calls the `core::rt` function `func` with `args`, each converted to its
    /// parameter's type.
    fn call_native_runtime(
        &mut self,
        func: NativeRuntimeFunc,
        args: &[ValueId],
    ) -> Result<Option<ValueId>, LowerError> {
        let db = self.module.db;
        let instance = func.instance(db, self.module.package.top_mod(db))?;
        let callee = self.module.func_ref(instance)?;
        let (params, ret) = self.module.signature_tys(instance)?;
        let args = args
            .iter()
            .zip(params)
            .map(|(&arg, ty)| self.coerce_value_to_ty(arg, ty))
            .collect::<Result<SmallVec<[ValueId; 8]>, _>>()?;
        let call = Call::new(self.module.inst_set(), callee, args);
        Ok(match ret {
            Some(ty) => Some(self.fb.insert_inst(call, ty)),
            None => {
                self.fb.insert_inst_no_result(call);
                None
            }
        })
    }

    fn emit_empty_revert(&mut self, overflow_flag: ValueId) -> Result<(), LowerError> {
        let loc = self.current_panic_location(false);
        let revert_block = self.get_or_build_shared_helper(SharedHelperKind::EmptyRevert(loc))?;
        let continue_block = self.fb.append_block();
        self.fb.insert_inst_no_result(Br::new(
            self.module.inst_set(),
            overflow_flag,
            revert_block,
            continue_block,
        ));
        self.fb.switch_to_block(continue_block);
        Ok(())
    }

    fn emit_panic_revert(&mut self, overflow_flag: ValueId, code: u64) -> Result<(), LowerError> {
        let loc = self.current_panic_location(false);
        let revert_block = self.get_or_build_shared_helper(SharedHelperKind::Panic(code, loc))?;
        let continue_block = self.fb.append_block();
        self.fb.insert_inst_no_result(Br::new(
            self.module.inst_set(),
            overflow_flag,
            revert_block,
            continue_block,
        ));
        self.fb.switch_to_block(continue_block);
        Ok(())
    }

    fn emit_division_by_zero_revert(&mut self, rhs: ValueId, ty: Type) -> Result<(), LowerError> {
        let zero = self.fb.make_imm_value(Immediate::zero(ty));
        let divisor_is_zero = self
            .fb
            .insert_inst(Eq::new(self.module.inst_set(), rhs, zero), Type::I1);
        self.emit_panic_revert(divisor_is_zero, PANIC_DIVISION_BY_ZERO)
    }

    fn lower_unchecked_div(
        &mut self,
        lhs: ValueId,
        rhs: ValueId,
        ty: Type,
        signed: bool,
    ) -> Result<ValueId, LowerError> {
        Ok(if self.module.is_native_target() && signed {
            self.fb.insert_inst(
                Sdiv::new(self.module.required_inst::<Sdiv>()?, lhs, rhs),
                ty,
            )
        } else if self.module.is_native_target() {
            self.fb.insert_inst(
                Udiv::new(self.module.required_inst::<Udiv>()?, lhs, rhs),
                ty,
            )
        } else if signed {
            self.fb.insert_inst(
                EvmSdiv::new(self.module.required_inst::<EvmSdiv>()?, lhs, rhs),
                ty,
            )
        } else {
            self.fb.insert_inst(
                EvmUdiv::new(self.module.required_inst::<EvmUdiv>()?, lhs, rhs),
                ty,
            )
        })
    }

    fn lower_unchecked_rem(
        &mut self,
        lhs: ValueId,
        rhs: ValueId,
        ty: Type,
        signed: bool,
    ) -> Result<ValueId, LowerError> {
        Ok(if self.module.is_native_target() && signed {
            self.fb.insert_inst(
                Smod::new(self.module.required_inst::<Smod>()?, lhs, rhs),
                ty,
            )
        } else if self.module.is_native_target() {
            self.fb.insert_inst(
                Umod::new(self.module.required_inst::<Umod>()?, lhs, rhs),
                ty,
            )
        } else if signed {
            self.fb.insert_inst(
                EvmSmod::new(self.module.required_inst::<EvmSmod>()?, lhs, rhs),
                ty,
            )
        } else {
            self.fb.insert_inst(
                EvmUmod::new(self.module.required_inst::<EvmUmod>()?, lhs, rhs),
                ty,
            )
        })
    }

    fn emit_signed_div_overflow_revert(
        &mut self,
        lhs: ValueId,
        rhs: ValueId,
        ty: Type,
    ) -> Result<(), LowerError> {
        let min = self.fb.make_imm_value(Immediate::signed_min(ty));
        let neg_one = self.fb.make_imm_value(Immediate::all_one(ty));
        let lhs_is_min = self
            .fb
            .insert_inst(Eq::new(self.module.inst_set(), lhs, min), Type::I1);
        let rhs_is_neg_one = self
            .fb
            .insert_inst(Eq::new(self.module.inst_set(), rhs, neg_one), Type::I1);
        let overflow = self.fb.insert_inst(
            And::new(self.module.inst_set(), lhs_is_min, rhs_is_neg_one),
            Type::I1,
        );
        self.emit_panic_revert(overflow, PANIC_OVERFLOW)
    }

    fn checked_index_value(
        &mut self,
        base_class: &RuntimeClass<'db>,
        index: &IndexSource<RLocalId>,
    ) -> Result<ValueId, LowerError> {
        let len = base_class.array_len(self.module.db).ok_or_else(|| {
            LowerError::Internal("index projection on non-array class".to_string())
        })?;
        self.checked_index_source(len, index)
    }

    fn checked_index_source(
        &mut self,
        len: u64,
        index: &IndexSource<RLocalId>,
    ) -> Result<ValueId, LowerError> {
        match index {
            IndexSource::Constant(index) => {
                let index = self.index_value(*index as u64);
                self.checked_runtime_index_value(len, index)
            }
            IndexSource::Dynamic(index) => {
                let local = *index;
                if let Some(index) = self.checked_indices.get(&(local, len)) {
                    return Ok(*index);
                }
                let index = self.local_value(local)?;
                let index = self.checked_runtime_index_value(len, index)?;
                self.checked_indices.insert((local, len), index);
                Ok(index)
            }
            IndexSource::Any => Err(LowerError::Internal(
                "analysis wildcard index reached Sonatina lowering".to_string(),
            )),
        }
    }

    /// `index`, checked to be below `len`: an out-of-range index panics. A
    /// constant in range needs no check; a check whose index is, or after
    /// sealing becomes, a constant out of range always reverts, and
    /// `drop_dead_index_accesses` deletes the access behind it.
    fn checked_runtime_index_value(
        &mut self,
        len: u64,
        index: ValueId,
    ) -> Result<ValueId, LowerError> {
        if let Value::Immediate { imm, .. } = self.fb.func.dfg.value(index)
            && let Some(constant) = immediate_to_u64_index(*imm)
            && constant < len
        {
            return Ok(self.index_value(constant));
        }
        let len_value = self.fb.make_imm_value(Immediate::from_i256(
            I256::from(len),
            self.fb.type_of(index),
        ));
        let in_bounds = self
            .fb
            .insert_inst(Lt::new(self.module.inst_set(), index, len_value), Type::I1);
        let out_of_bounds = self
            .fb
            .insert_inst(IsZero::new(self.module.inst_set(), in_bounds), Type::I1);
        self.index_checks.push(IndexCheck {
            block: self
                .fb
                .current_block()
                .expect("an index check is in a block"),
            in_bounds: self
                .fb
                .func
                .dfg
                .value_inst(in_bounds)
                .expect("`lt` has a result"),
            len,
        });
        self.emit_panic_revert(out_of_bounds, PANIC_INDEX_OUT_OF_BOUNDS)?;
        Ok(index)
    }

    fn variant_ref(&self, variant: VariantId<'db>) -> Result<EnumVariantRef, LowerError> {
        let ty = self
            .module
            .type_cache
            .get(&variant.enum_layout)
            .copied()
            .ok_or_else(|| {
                LowerError::Internal("enum type must be declared before use".to_string())
            })?;
        let Type::Compound(compound) = ty else {
            return Err(LowerError::Internal(
                "enum type is not compound".to_string(),
            ));
        };
        self.fb
            .module_builder
            .ctx
            .with_ty_store(|_store| EnumVariantRef::new(compound, variant.index as u32))
            .pipe(Ok)
    }

    /// The `len < 32` bytes at `ptr` in the high bytes of a word, the rest
    /// zero, read with `evm_mload_bytes` so no byte past `ptr + len` is read.
    fn read_short_word(&mut self, ptr: ValueId, len: ValueId) -> Result<ValueId, LowerError> {
        let inst_set = self.module.inst_set();
        let raw = self.fb.insert_inst(
            EvmMloadBytes::new(self.module.required_inst::<EvmMloadBytes>()?, ptr, len),
            Type::I256,
        );
        let three = self.fb.make_imm_value(I256::from(3u64));
        let bits = self
            .fb
            .insert_inst(Shl::new(inst_set, three, len), Type::I256);
        let word_bits = self.fb.make_imm_value(I256::from(256u64));
        let shift = self
            .fb
            .insert_inst(Sub::new(inst_set, word_bits, bits), Type::I256);
        Ok(self
            .fb
            .insert_inst(Shl::new(inst_set, shift, raw), Type::I256))
    }

    fn index_value(&mut self, value: u64) -> ValueId {
        self.fb.make_imm_value(I256::from(value))
    }

    fn offset_address_unscaled(
        &mut self,
        base: ValueId,
        units: u64,
    ) -> Result<ValueId, LowerError> {
        if units == 0 {
            return Ok(base);
        }
        let ty = self.fb.type_of(base);
        let offset_ty = if ty.is_integral() {
            ty
        } else {
            self.module.address_int_ty(AddressSpace::Memory)
        };
        let offset = self
            .fb
            .make_imm_value(Immediate::from_i256(I256::from(units), offset_ty));
        self.offset_address(base, offset)
    }

    /// Steps `base` by `offset` bytes, or words in a word-addressed space. An
    /// integer address keeps its type: an EVM memory address is a `usize` and
    /// a storage slot a word. A pointer steps as a memory address, with `gep`
    /// where that is a pointer.
    fn offset_address(&mut self, base: ValueId, offset: ValueId) -> Result<ValueId, LowerError> {
        let ty = Some(self.fb.type_of(base))
            .filter(|ty| ty.is_integral())
            .unwrap_or_else(|| self.module.address_ty(AddressSpace::Memory));
        let base = self.coerce_value_to_ty(base, ty)?;
        let is = self.module.inst_set();
        Ok(if ty.is_integral() {
            let offset = self.cast_scalar(offset, ty)?;
            self.fb.insert_inst(Add::new(is, base, offset), ty)
        } else {
            let offset =
                self.cast_scalar(offset, self.module.address_int_ty(AddressSpace::Memory))?;
            self.fb
                .insert_inst(Gep::new(is, smallvec![base, offset]), ty)
        })
    }

    fn offset_ptr_array_elem_address(
        &mut self,
        base: ValueId,
        layout: &ArrayLayout<'db>,
        index: usize,
        space: AddressSpace,
    ) -> Result<ValueId, LowerError> {
        let offset = RuntimeMemoryLayout::for_space(self.module.db, space)
            .array_element_offset(layout, index as u64)?;
        self.offset_address_unscaled(base, offset)
    }

    fn offset_ptr_variant_field_address(
        &mut self,
        base: ValueId,
        variant: VariantId<'db>,
        field: FieldIndex,
        space: AddressSpace,
    ) -> Result<ValueId, LowerError> {
        let offset = RuntimeMemoryLayout::for_space(self.module.db, space)
            .variant_field_offset(variant, field)?;
        self.offset_address_unscaled(base, offset)
    }

    fn ptr_index_stride_for_space(
        &self,
        class: &RuntimeClass<'db>,
        space: AddressSpace,
    ) -> Result<u64, LowerError> {
        Ok(RuntimeMemoryLayout::for_space(self.module.db, space).index_stride(class)?)
    }
}

struct LowerBodyContext<'a, 'db> {
    db: &'db DriverDataBase,
    body: &'a RuntimeBody<'db>,
    context: String,
    block: Option<RBlockId>,
    stmt: Option<usize>,
}

impl<'a, 'db> LowerBodyContext<'a, 'db> {
    fn wrap(self, err: LowerError) -> LowerError {
        let excerpt = self.block.map_or_else(
            || mir::format_runtime_body(self.db, self.body),
            |block| mir::format_runtime_body_excerpt(self.db, self.body, block, self.stmt),
        );
        match err {
            LowerError::RuntimeLower(_) => err,
            LowerError::Unsupported(message) => LowerError::Unsupported(format!(
                "{}: {message}\n\nrMIR context:\n{}",
                self.context, excerpt
            )),
            LowerError::Internal(message) => LowerError::Internal(format!(
                "{}: {message}\n\nrMIR context:\n{}",
                self.context, excerpt
            )),
        }
    }
}

fn compute_reachable_blocks<'db>(body: &RuntimeBody<'db>) -> Vec<bool> {
    let mut reachable = vec![false; body.blocks.len()];
    let mut worklist = vec![0usize];
    while let Some(idx) = worklist.pop() {
        if std::mem::replace(&mut reachable[idx], true) {
            continue;
        }
        for succ in body.blocks[idx].terminator.successors() {
            worklist.push(succ.as_u32() as usize);
        }
    }
    reachable
}

trait Pipe: Sized {
    fn pipe<T>(self, f: impl FnOnce(Self) -> T) -> T {
        f(self)
    }
}

impl<T> Pipe for T {}

/// Whether C passes `ty` as Fe does: an `i32`, an `i64` or a pointer. Only
/// these cross between Fe and C, through `extern` declarations and
/// `#[unsafe(export)]` functions.
pub(super) fn is_c_abi_value(ty: &Type, ctx: &ModuleCtx) -> bool {
    matches!(ty, Type::I32 | Type::I64) || ty.is_pointer(ctx)
}

/// Where the statements that only build the data of a revert begin, or the
/// length of the block when it does not end in a revert.
///
/// Native and WebAssembly targets have no revert data: the revert is lowered
/// to a trap, which ignores its operands. The statements before it that
/// compute the payload, a run of constants, allocations and stores into those
/// allocations, then do nothing the program can observe, and they are not
/// lowered. This keeps a failed assertion from needing an allocation. The run
/// ends at the first statement that can do anything else, so a call, a load or
/// a store to other memory before the revert keeps everything up to and
/// including it. A WebAssembly instance outlives a trap, so such a store must
/// stay.
fn revert_payload_start(block: &RBlock<'_>) -> usize {
    if !matches!(
        block.terminator,
        RTerminator::Revert { .. } | RTerminator::RevertEmpty
    ) {
        return block.stmts.len();
    }
    let is_payload_stmt = |stmt: &RStmt<'_>| {
        matches!(
            stmt,
            RStmt::Assign {
                expr: RExpr::ConstScalar(_)
                    | RExpr::Builtin(
                        RuntimeBuiltin::Malloc { .. }
                            | RuntimeBuiltin::Mstore { .. }
                            | RuntimeBuiltin::StoreConstBytes { .. }
                    ),
                ..
            }
        )
    };
    let mut start = block
        .stmts
        .iter()
        .rposition(|stmt| !is_payload_stmt(stmt))
        .map_or(0, |last| last + 1);
    loop {
        let run = &block.stmts[start..];
        let allocations = run
            .iter()
            .filter_map(|stmt| match stmt {
                RStmt::Assign {
                    dst,
                    expr: RExpr::Builtin(RuntimeBuiltin::Malloc { .. }),
                } => Some(*dst),
                _ => None,
            })
            .collect::<FxHashSet<_>>();
        let Some(store) = run.iter().rposition(|stmt| {
            matches!(
                stmt,
                RStmt::Assign {
                    expr: RExpr::Builtin(
                        RuntimeBuiltin::Mstore { addr: dst, .. }
                            | RuntimeBuiltin::StoreConstBytes { dst, .. }
                    ),
                    ..
                } if !allocations.contains(dst)
            )
        }) else {
            return start;
        };
        start += store + 1;
    }
}

fn trap_kind_code(kind: TrapKind) -> u8 {
    match kind {
        TrapKind::Panic => 0,
        TrapKind::Todo => 1,
        TrapKind::UnwrapErr => 2,
        TrapKind::IndexOutOfBounds => 3,
        TrapKind::Unreachable => 4,
    }
}

fn constant_revert_payload(block: &RBlock<'_>) -> Option<(usize, Vec<u8>)> {
    let RTerminator::Revert { offset, len } = block.terminator else {
        return None;
    };
    let start = block.stmts.len().checked_sub(4)?;
    let [s_len, s_alloc, s_malloc, s_store] = &block.stmts[start..] else {
        return None;
    };
    let RStmt::Assign {
        dst: len_dst,
        expr: RExpr::ConstScalar(ConstScalar::Int { words, .. }),
    } = s_len
    else {
        return None;
    };
    let RStmt::Assign {
        dst: alloc_dst,
        expr: RExpr::ConstScalar(_),
    } = s_alloc
    else {
        return None;
    };
    let RStmt::Assign {
        dst: malloc_dst,
        expr: RExpr::Builtin(RuntimeBuiltin::Malloc { size }),
    } = s_malloc
    else {
        return None;
    };
    let RStmt::Assign {
        expr: RExpr::Builtin(RuntimeBuiltin::StoreConstBytes { dst, bytes }),
        ..
    } = s_store
    else {
        return None;
    };
    if *len_dst != len
        || *malloc_dst != offset
        || *size != *alloc_dst
        || *dst != offset
        || bytes_to_i256(words, false).to_u256() != sonatina_ir::U256::from(bytes.len())
    {
        return None;
    }
    if *len_dst == *alloc_dst || *len_dst == *malloc_dst || *alloc_dst == *malloc_dst {
        return None;
    }
    Some((start, bytes.to_vec()))
}

fn linkage_for_runtime(linkage: RuntimeLinkage) -> Linkage {
    match linkage {
        RuntimeLinkage::Private => Linkage::Private,
        RuntimeLinkage::Internal => Linkage::Public,
        RuntimeLinkage::External => Linkage::External,
    }
}

fn intrinsic_arith_binop(op: IntrinsicArithBinOp) -> ArithBinOp {
    match op {
        IntrinsicArithBinOp::Add => ArithBinOp::Add,
        IntrinsicArithBinOp::Sub => ArithBinOp::Sub,
        IntrinsicArithBinOp::Mul => ArithBinOp::Mul,
        IntrinsicArithBinOp::Div => ArithBinOp::Div,
        IntrinsicArithBinOp::Rem => ArithBinOp::Rem,
        IntrinsicArithBinOp::Pow => ArithBinOp::Pow,
    }
}

fn scalar_ty<'db>(scalar: &ScalarClass<'db>) -> Type {
    match scalar.repr {
        ScalarRepr::Bool => Type::I1,
        ScalarRepr::Int { bits, .. } => int_ty(bits),
        ScalarRepr::FixedBytes { len } => fixed_bytes_ty(len),
        ScalarRepr::Address { .. } => Type::I256,
    }
}

/// Whether `lane` holds fewer bytes than its scalar, a packed newtype's
/// field: the scalar's low bytes.
fn lane_narrows(lane: StorageLane, scalar: &ScalarClass<'_>) -> bool {
    matches!(scalar.repr, ScalarRepr::Int { bits, .. } if lane.bit_width() < u32::from(bits))
}

/// A word mask selecting `lane`'s bytes, or every other byte if `invert`.
fn lane_mask(lane: StorageLane, invert: bool) -> Immediate {
    let mut bytes = [0u8; 32];
    for byte in lane.byte_offset..lane.byte_offset + lane.byte_width {
        // Byte `k` from the low-order end is byte `31 - k` big-endian.
        bytes[31 - byte as usize] = 0xff;
    }
    if invert {
        for byte in &mut bytes {
            *byte = !*byte;
        }
    }
    Immediate::from_i256(I256::from_be_bytes(&bytes), Type::I256)
}

fn scalar_word_ty<'db>(scalar: &ScalarClass<'db>) -> Type {
    match scalar.repr {
        ScalarRepr::Bool
        | ScalarRepr::Int { .. }
        | ScalarRepr::FixedBytes { .. }
        | ScalarRepr::Address { .. } => Type::I256,
    }
}

fn cast_int_value<I: LoweringInstSet>(
    fb: &mut FunctionBuilder<InstInserter>,
    is: &I,
    value: ValueId,
    target_ty: Type,
    signed: bool,
) -> ValueId {
    let current_ty = fb.type_of(value);
    if current_ty == target_ty {
        return value;
    }

    let current_bits = int_bits(current_ty);
    let target_bits = int_bits(target_ty);
    if current_bits > target_bits {
        fb.insert_inst(Trunc::new(is, value, target_ty), target_ty)
    } else if current_bits < target_bits {
        if signed && current_ty != Type::I1 {
            fb.insert_inst(Sext::new(is, value, target_ty), target_ty)
        } else {
            fb.insert_inst(Zext::new(is, value, target_ty), target_ty)
        }
    } else {
        value
    }
}

fn int_ty(bits: u16) -> Type {
    match bits {
        0 | 1 => Type::I1,
        2..=8 => Type::I8,
        9..=16 => Type::I16,
        17..=32 => Type::I32,
        33..=64 => Type::I64,
        65..=128 => Type::I128,
        _ => Type::I256,
    }
}

fn fixed_bytes_ty(len: u16) -> Type {
    int_ty(len.saturating_mul(8))
}

fn int_bits(ty: Type) -> u16 {
    match ty {
        Type::I1 => 1,
        Type::I8 => 8,
        Type::I16 => 16,
        Type::I32 => 32,
        Type::I64 => 64,
        Type::I128 => 128,
        Type::I256 => 256,
        _ => 256,
    }
}

fn bytes_to_i256(bytes: &[u8], signed: bool) -> I256 {
    if bytes.is_empty() {
        return I256::zero();
    }
    let _ = signed;
    I256::from_be_bytes(bytes)
}

/// The selector of Solidity's `Panic(uint256)`.
const PANIC_SELECTOR: [u8; 4] = [0x4e, 0x48, 0x7b, 0x71];

fn panic_selector_immediate() -> Immediate {
    let mut bytes = [0; 32];
    bytes[..4].copy_from_slice(&PANIC_SELECTOR);
    Immediate::from_i256(bytes_to_i256(&bytes, false), Type::I256)
}

/// The value of `ty` whose bits are all zero: an immediate for an integer or
/// enum tag, `zero.T` for the unit value and compound types.
fn zero_for_type(fb: &mut FunctionBuilder<InstInserter>, ty: Type) -> ValueId {
    if ty.is_integral() || ty.is_enum_tag() {
        fb.make_imm_value(Immediate::zero(ty))
    } else {
        fb.make_zero_value(ty)
    }
}

fn condition_to_i1<I: LoweringInstSet>(
    fb: &mut FunctionBuilder<InstInserter>,
    cond: ValueId,
    is: &I,
) -> ValueId {
    if fb.type_of(cond) == Type::I1 {
        cond
    } else {
        let zero = zero_for_type(fb, fb.type_of(cond));
        fb.insert_inst(Ne::new(is, cond, zero), Type::I1)
    }
}

fn stable_hash<T: Hash>(value: &T) -> u64 {
    let mut hasher = DefaultHasher::new();
    value.hash(&mut hasher);
    hasher.finish()
}

fn runtime_section_refs_match(lhs: &mir::RuntimeSectionRef, rhs: &mir::RuntimeSectionRef) -> bool {
    lhs.object() == rhs.object() && lhs.section() == rhs.section()
}

fn compute_section_membership<'db>(
    db: &'db DriverDataBase,
    package: &RuntimePackage<'db>,
) -> FxHashMap<mir::RuntimeInstance<'db>, Vec<mir::RuntimeSectionRef>> {
    let mut membership =
        FxHashMap::<mir::RuntimeInstance<'db>, Vec<mir::RuntimeSectionRef>>::default();
    for &object in package.objects(db) {
        for section in object.sections(db) {
            let section_ref = mir::RuntimeSectionRef::Local {
                object: object.name(db).clone(),
                section: section.name.clone(),
            };
            let mut stack = vec![section.entry.instance(db)];
            let mut seen = rustc_hash::FxHashSet::default();
            while let Some(instance) = stack.pop() {
                if !seen.insert(instance) {
                    continue;
                }
                membership
                    .entry(instance)
                    .or_default()
                    .push(section_ref.clone());
                for call in instance.calls(db) {
                    stack.push(call.callee);
                }
            }
        }
    }
    membership
}

fn code_region_symbol<'db>(
    db: &'db DriverDataBase,
    package: &RuntimePackage<'db>,
    region: mir::RuntimeCodeRegion<'db>,
) -> String {
    package
        .code_regions(db)
        .iter()
        .find(|resolved| resolved.region(db) == region)
        .map_or_else(
            || format!("code_region_{}", stable_hash(&region)),
            |resolved| resolved.symbol(db).clone(),
        )
}

fn immediate_to_u64_index(imm: Immediate) -> Option<u64> {
    let value = imm.as_i256();
    if value.is_negative() || value > I256::from(u64::MAX) {
        return None;
    }
    Some(value.to_u256().low_u64())
}

trait ProjectionType<'db> {
    fn ty_for_object_projection(&mut self, class: &RuntimeClass<'db>) -> Result<Type, LowerError>;
    fn ty_for_const_projection(&mut self, class: &RuntimeClass<'db>) -> Result<Type, LowerError>;
}

impl<'db, 'a, I: LoweringInstSet + 'static> ProjectionType<'db> for ModuleLowerer<'db, 'a, I> {
    fn ty_for_object_projection(&mut self, class: &RuntimeClass<'db>) -> Result<Type, LowerError> {
        let field_ty = self.ty_for_class(class)?;
        Ok(self.builder.objref_type(field_ty))
    }

    fn ty_for_const_projection(&mut self, class: &RuntimeClass<'db>) -> Result<Type, LowerError> {
        let field_ty = self.ty_for_class(class)?;
        Ok(self.builder.constref_type(field_ty))
    }
}
