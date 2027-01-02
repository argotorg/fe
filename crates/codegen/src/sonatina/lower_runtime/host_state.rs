//! The process state the native host capabilities read, through extern
//! functions that `std` declares and the compiler defines here. The entry
//! stores its `argc` and `argv` in private globals, which stay zero outside
//! an executable's entry; `environ` is the C library's.

#[cfg(any(feature = "cranelift", feature = "wasm"))]
use rustc_hash::FxHashSet;
#[cfg(any(feature = "cranelift", feature = "wasm"))]
use sonatina_ir::{
    HasInst, Module, Type,
    func_cursor::{CursorLocation, FuncCursor},
    inst::{
        cast::IntToPtr,
        data::{SymAddr, SymbolRef},
    },
};
use sonatina_ir::{
    Linkage,
    func_cursor::InstInserter,
    global_variable::GlobalVariableData,
    inst::{control_flow::Return, data::Mload},
    module::FuncRef,
};

use super::{LowerError, LoweringInstSet, ModuleLowerer};

/// A value of the process's that the host capabilities read.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub(crate) enum HostState {
    Argc,
    Argv,
    Environ,
}

impl HostState {
    pub(crate) const ALL: [Self; 3] = [Self::Argc, Self::Argv, Self::Environ];

    /// The values the native entry stores, in the order of its C arguments.
    #[cfg(feature = "cranelift")]
    pub(crate) const ENTRY: [Self; 2] = [Self::Argc, Self::Argv];

    /// The extern function `std` reads the value with.
    pub(crate) fn accessor(self) -> &'static str {
        match self {
            Self::Argc => "__fe_native_argc",
            Self::Argv => "__fe_native_argv",
            Self::Environ => "__fe_native_environ",
        }
    }

    /// The global that holds the value.
    pub(crate) fn global(self) -> &'static str {
        match self {
            Self::Argc => "__fe_argc",
            Self::Argv => "__fe_argv",
            Self::Environ => "environ",
        }
    }

    /// The module defines the entry's globals, and the C library `environ`.
    fn linkage(self) -> Linkage {
        match self {
            Self::Argc | Self::Argv => Linkage::Private,
            Self::Environ => Linkage::External,
        }
    }

    pub(super) fn from_accessor(symbol: &str) -> Option<Self> {
        Self::ALL
            .into_iter()
            .find(|state| state.accessor() == symbol)
    }

    /// Checks that a bare declaration matches the original Fe signature of this
    /// compiler-synthesized host state accessor before native pointer lowering
    /// erases pointer depth (`**u8` -> `*i8`).
    pub(super) fn matches_fe_signature<'db>(
        self,
        db: &'db driver::DriverDataBase,
        func: hir::hir_def::Func<'db>,
    ) -> bool {
        use hir::analysis::ty::{
            AddressSpace,
            ty_def::{PrimTy, TyData},
        };
        if func.is_variadic(db)
            || func.params(db).next().is_some()
            || !func.has_explicit_return_ty(db)
        {
            return false;
        }
        let ret = func.return_ty(db);
        match self {
            Self::Argc => matches!(
                ret.data(db),
                TyData::TyBase(hir::analysis::ty::ty_def::TyBase::Prim(PrimTy::I32))
            ),
            Self::Argv | Self::Environ => {
                let Some((inner, AddressSpace::Memory)) = ret.as_ptr(db) else {
                    return false;
                };
                let Some((leaf, AddressSpace::Memory)) = inner.as_ptr(db) else {
                    return false;
                };
                matches!(
                    leaf.data(db),
                    TyData::TyBase(hir::analysis::ty::ty_def::TyBase::Prim(PrimTy::U8))
                )
            }
        }
    }
}

impl<I: LoweringInstSet> ModuleLowerer<'_, '_, I> {
    /// Defines `func`, the accessor of `state`, as a load of its global.
    pub(super) fn define_host_state_accessor(
        &mut self,
        func: FuncRef,
        state: HostState,
    ) -> Result<(), LowerError> {
        let ty = self
            .builder
            .sig(func, |sig| sig.ret_tys().first().copied())
            .ok_or_else(|| {
                LowerError::Internal(format!("`{}` returns no value", state.accessor()))
            })?;
        let global = self.builder.declare_gv(GlobalVariableData::new(
            state.global().to_string(),
            ty,
            state.linkage(),
            false,
            None,
        ));
        let mut fb = self.builder.func_builder::<InstInserter>(func);
        let entry = fb.append_block();
        fb.switch_to_block(entry);
        let address = fb.make_global_value(global);
        let value = fb.insert_inst(Mload::new(self.inst_set, address, ty), ty);
        fb.insert_inst_no_result(Return::new_single(self.inst_set, value));
        fb.seal_all();
        fb.finish();
        Ok(())
    }
}

/// Drops dead `core::rt` panic buffer accessor declarations after optimization
/// and materializes `.bss` globals and accessor bodies only for the ones still
/// reachable from public entry points.
#[cfg(any(feature = "cranelift", feature = "wasm"))]
pub(crate) fn finalize_panic_state_accessors<I>(
    module: &Module,
    inst_set: &I,
    reached: &FxHashSet<FuncRef>,
) -> Result<(), LowerError>
where
    I: HasInst<SymAddr> + HasInst<IntToPtr> + HasInst<Return>,
{
    let ptr_ty = module.ctx.type_layout.pointer_repl();
    for func in module.funcs() {
        // Matching by name is sound: only an external declaration can be an
        // accessor, and its `__fe_` name is in the compiler-reserved
        // namespace (`COMPILER_SYMBOL_PREFIX`), which only core may declare.
        if module.ctx.func_linkage(func) != Linkage::External {
            continue;
        }
        let Some(state) = module
            .ctx
            .func_sig(func, |sig| PanicState::from_accessor(sig.name()))
        else {
            continue;
        };
        if !reached.contains(&func) {
            module.remove_func(func);
            continue;
        }
        let ret_ty = module
            .ctx
            .func_sig(func, |sig| sig.ret_tys().first().copied())
            .ok_or_else(|| {
                LowerError::Internal(format!("`{}` returns no value", state.accessor()))
            })?;
        module.ctx.update_func_linkage(func, Linkage::Private);
        let gv_ty = match state {
            PanicState::ReportBuf => module
                .ctx
                .with_ty_store_mut(|s| s.make_array(Type::I8, 288)),
            PanicState::DataBuf => module.ctx.with_ty_store_mut(|s| s.make_array(Type::I8, 64)),
            PanicState::ActiveFlag => Type::I8,
        };
        let global = module.ctx.with_gv_store_mut(|s| {
            if s.lookup_gv(state.global()).is_some() {
                return Err(LowerError::Internal(format!(
                    "global `{}` already exists",
                    state.global()
                )));
            }
            Ok(s.make_gv(GlobalVariableData::new(
                state.global().to_string(),
                gv_ty,
                Linkage::Private,
                false,
                None,
            )))
        })?;
        module.func_store.modify(func, |function| {
            let entry = function.dfg.make_block();
            function.layout.append_block(entry);
            let mut cursor = InstInserter::at_location(CursorLocation::BlockBottom(entry));
            let addr_inst = cursor
                .append_inst_data(function, SymAddr::new(inst_set, SymbolRef::Global(global)));
            let address = cursor.make_result(function, addr_inst, ptr_ty);
            cursor.attach_result(function, addr_inst, address);
            let ret = if ret_ty == ptr_ty {
                address
            } else {
                let cast_inst =
                    cursor.append_inst_data(function, IntToPtr::new(inst_set, address, ret_ty));
                let cast = cursor.make_result(function, cast_inst, ret_ty);
                cursor.attach_result(function, cast_inst, cast);
                cast
            };
            cursor.append_inst_data(function, Return::new_single(inst_set, ret));
        });
    }
    Ok(())
}

/// Compiler-owned `.bss` globals used by `core::rt` panic reporting so OOM and
/// re-entrancy handling never require heap allocation.
#[cfg(any(feature = "cranelift", feature = "wasm"))]
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub(crate) enum PanicState {
    ReportBuf,
    DataBuf,
    ActiveFlag,
}

#[cfg(any(feature = "cranelift", feature = "wasm"))]
impl PanicState {
    pub(crate) const ALL: [Self; 3] = [Self::ReportBuf, Self::DataBuf, Self::ActiveFlag];

    pub(crate) fn accessor(self) -> &'static str {
        match self {
            Self::ReportBuf => "__fe_panic_buf",
            Self::DataBuf => "__fe_panic_data_buf",
            Self::ActiveFlag => "__fe_panic_active_ptr",
        }
    }

    pub(crate) fn global(self) -> &'static str {
        match self {
            Self::ReportBuf => "__fe_panic_buf",
            Self::DataBuf => "__fe_panic_data_buf",
            Self::ActiveFlag => "__fe_panic_active",
        }
    }

    pub(super) fn from_accessor(symbol: &str) -> Option<Self> {
        Self::ALL
            .into_iter()
            .find(|state| state.accessor() == symbol)
    }
}
