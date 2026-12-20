use crate::{HirDb, span::DynLazySpan};
pub mod analysis_pass;
pub mod core_requirements;
pub mod diagnostics;
pub mod place;
pub mod semantic;

use self::analysis_pass::{
    AbiStructLowerPass, AnalysisPassManager, AttrMisusePass, ErrorLowerPass, EventLowerPass,
    MsgLowerPass, ParsingPass,
};
use self::name_resolution::ImportAnalysisPass;
use self::ty::{
    AdtDefAnalysisPass, BodyAnalysisPass, ContractAnalysisPass, DefConflictAnalysisPass,
    FuncAnalysisPass, ImplAnalysisPass, ImplTraitAnalysisPass, MsgAnalysisPass, TraitAnalysisPass,
    TypeAliasAnalysisPass, WrittenTypeBoundsPass,
};

#[salsa::db]
pub trait HirAnalysisDb: HirDb {}

#[salsa::db]
impl<T> HirAnalysisDb for T where T: HirDb {}

pub mod name_resolution;
pub mod ty;

pub(crate) fn initialize_pre_contract_analysis_pass() -> AnalysisPassManager {
    let mut pass_manager = AnalysisPassManager::new();
    pass_manager.add_module_pass("Parsing", Box::new(ParsingPass {}));
    pass_manager.add_module_pass("AttrMisuse", Box::new(AttrMisusePass {}));
    pass_manager.add_module_pass("MsgLower", Box::new(MsgLowerPass {}));
    pass_manager.add_module_pass("EventLower", Box::new(EventLowerPass {}));
    pass_manager.add_module_pass("ErrorLower", Box::new(ErrorLowerPass {}));
    pass_manager.add_module_pass("AbiStructLower", Box::new(AbiStructLowerPass {}));
    pass_manager.add_module_pass("MsgAnalysis", Box::new(MsgAnalysisPass {}));
    pass_manager.add_module_pass("DefConflict", Box::new(DefConflictAnalysisPass {}));
    pass_manager.add_module_pass("Import", Box::new(ImportAnalysisPass {}));
    pass_manager.add_module_pass("AdtDef", Box::new(AdtDefAnalysisPass {}));
    pass_manager.add_module_pass("TypeAlias", Box::new(TypeAliasAnalysisPass {}));
    pass_manager.add_module_pass("Trait", Box::new(TraitAnalysisPass {}));
    pass_manager.add_module_pass("Impl", Box::new(ImplAnalysisPass {}));
    pass_manager.add_module_pass("ImplTrait", Box::new(ImplTraitAnalysisPass {}));
    pass_manager.add_module_pass("Func", Box::new(FuncAnalysisPass {}));
    pass_manager.add_module_pass("WrittenTypeBounds", Box::new(WrittenTypeBoundsPass {}));
    pass_manager.add_module_pass("Body", Box::new(BodyAnalysisPass {}));
    pass_manager
}

pub fn initialize_analysis_pass() -> AnalysisPassManager {
    let mut pass_manager = initialize_pre_contract_analysis_pass();
    pass_manager.add_module_pass("Contract", Box::new(ContractAnalysisPass {}));
    pass_manager
}

#[derive(Debug, Clone, PartialEq, Eq, Hash)]
pub struct Spanned<'db, T> {
    pub data: T,
    pub span: DynLazySpan<'db>,
}

impl<'db, T> Spanned<'db, T> {
    pub fn new(data: T, span: DynLazySpan<'db>) -> Self {
        Self { data, span }
    }
}

/// Whether the trust completeness check is on (`FE_TRUST_ORACLE`).
pub fn trust_oracle_enabled() -> bool {
    semantic::ctfe::oracle::enabled()
}

/// Switches the completeness check's recording. Passing `true` starts a fresh
/// per-ingot oracle scope, clearing records from any earlier workspace member;
/// passing `false` keeps dependency diagnostics out of the recorded set.
pub fn set_trust_oracle_recording(on: bool) {
    semantic::ctfe::oracle::set_recording(on);
}

/// Runs `f` with trust-oracle recording paused, restoring the previous
/// recording state afterwards without clearing the current root's records.
pub fn without_trust_oracle_recording<T>(f: impl FnOnce() -> T) -> T {
    semantic::ctfe::oracle::without_recording(f)
}

/// Compares recorded oracle evidence against denials collected across all
/// checked modules of `top_mod`'s package.
pub fn report_trust_oracle_unjudged<'db>(
    db: &'db dyn HirAnalysisDb,
    top_mod: crate::hir_def::TopLevelMod<'db>,
) {
    semantic::access::report_trust_oracle_unjudged(db, top_mod);
}
