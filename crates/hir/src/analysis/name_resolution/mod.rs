pub mod diagnostics;

mod import_resolver;
pub(crate) mod items_in_scope;
pub(crate) mod method_selection;
mod name_resolver;
pub mod path_resolver;
pub(crate) mod traits_in_scope;
mod visibility_checker;
use visibility_checker::is_scope_nameable_by_plain_path;
pub use visibility_checker::is_scope_visible_from;
pub(crate) use visibility_checker::is_use_visible;

use crate::core::hir_def::TopLevelMod;
pub use import_resolver::ResolvedImports;
pub use items_in_scope::items_in_scope;
pub(crate) use name_resolver::PropagationResult;
pub use name_resolver::{
    EarlyNameQueryId, NameDerivation, NameDomain, NameRes, NameResBucket, NameResKind,
    NameResolutionError, QueryDirective,
};
pub(crate) use path_resolver::{
    FamilyTraitHead, FamilyTraitHeadResolution, resolve_family_trait_head,
    resolve_trait_path_definition, resolve_type_path_definition, resolve_valid_trait_path,
};
pub use path_resolver::{
    PathRes, PathResError, PathResErrorKind, ResolvedVariant, resolve_ident_to_bucket, resolve_path,
};
pub(crate) use path_resolver::{
    TypePosition, resolve_name_res_with_minter, resolve_path_with_minter,
    resolve_path_with_observer_and_minter, resolve_trait_path_with_observer_and_minter,
    resolve_type_position_path_with_minter, segment_visibility_error, trait_arg_path_diag,
};
pub(crate) use path_resolver::{
    earliest_conflicting_inherent_const_impl, shadowed_inherent_fn_for_const,
};
use tracing::debug;
pub use traits_in_scope::available_traits_in_scope;

use self::{diagnostics::ImportDiag, import_resolver::DefaultImporter};
use crate::analysis::{
    HirAnalysisDb, analysis_pass::ModuleAnalysisPass, diagnostics::DiagnosticVoucher,
};

#[salsa::tracked]
pub fn resolve_query<'db>(
    db: &'db dyn HirAnalysisDb,
    query: EarlyNameQueryId<'db>,
) -> NameResBucket<'db> {
    let importer = DefaultImporter;
    let mut name_resolver = name_resolver::NameResolver::new(db, &importer);
    name_resolver.resolve_query(query)
}

pub(crate) fn walk_open<'db>(
    db: &'db dyn HirAnalysisDb,
    query: EarlyNameQueryId<'db>,
    domain: NameDomain,
    cx: &mut crate::core::meta_pending::CheckCx<'db>,
) -> Result<NameResBucket<'db>, crate::hir_def::Mod<'db>> {
    name_resolver::NameResolver::new(db, &DefaultImporter).walk(query, Some((cx, domain)))
}

pub(crate) fn glob_resolutions<'db>(
    db: &'db dyn HirAnalysisDb,
    target: crate::hir_def::scope_graph::ScopeId<'db>,
    from: crate::hir_def::scope_graph::ScopeId<'db>,
) -> rustc_hash::FxHashMap<crate::hir_def::IdentId<'db>, Vec<NameRes<'db>>> {
    name_resolver::NameResolver::new(db, &DefaultImporter)
        .collect_all_resolutions_for_glob(target, from)
}

/// Performs import resolution analysis. This pass only checks correctness of
/// the imports and doesn't emit other name resolutions errors.
pub struct ImportAnalysisPass {}

impl ModuleAnalysisPass for ImportAnalysisPass {
    fn run_on_module<'db>(
        &mut self,
        db: &'db dyn HirAnalysisDb,
        top_mod: TopLevelMod<'db>,
    ) -> Vec<Box<dyn DiagnosticVoucher + 'db>> {
        let view = top_mod.ingot_view(db);
        resolve_imports(db, view)
            .0
            .iter()
            .filter(|diag| diag.top_mod(db) == top_mod)
            .map(|diag| Box::new(diag.clone()) as _)
            .collect()
    }
}

#[salsa::tracked(cycle_initial=resolve_imports_raw_cycle_initial)]
pub(crate) fn resolve_imports_raw<'db>(
    db: &'db dyn HirAnalysisDb,
    view: crate::hir_def::IngotView<'db>,
) -> (
    Vec<import_resolver::RawImportDiag<'db>>,
    ResolvedImports<'db>,
) {
    let resolver = import_resolver::ImportResolver::new(db, view);
    let (imports, diags) = resolver.resolve_imports();
    (diags, imports)
}
fn resolve_imports_raw_cycle_initial<'db>(
    db: &'db dyn HirAnalysisDb,
    _: salsa::Id,
    view: crate::hir_def::IngotView<'db>,
) -> (
    Vec<import_resolver::RawImportDiag<'db>>,
    ResolvedImports<'db>,
) {
    // Log initial cycle value creation for debugging
    debug!(
        "[CYCLE INITIAL] Creating initial value for resolve_imports cycle in ingot '{}' (kind={:?}, stage={:?})",
        view.ingot(db).base(db),
        view.ingot(db).kind(db),
        view.stage(db)
    );

    // Return empty results for the initial value in case of a cycle
    // This provides a starting point for fixpoint iteration
    (Vec::new(), ResolvedImports::default())
}

#[salsa::tracked]
pub fn resolve_imports<'db>(
    db: &'db dyn HirAnalysisDb,
    view: crate::hir_def::IngotView<'db>,
) -> (Vec<ImportDiag<'db>>, ResolvedImports<'db>) {
    let (raw_diags, imports) = resolve_imports_raw(db, view);
    let filter_pending =
        !raw_diags.is_empty() && crate::core::meta_pending::has_pending_mods_in_graph(db, view);
    let diags = raw_diags
        .iter()
        .filter(|(meta, diag)| {
            if !filter_pending {
                return true;
            }
            let Some((use_, idx, domain)) = meta else {
                return true;
            };
            if matches!(diag, ImportDiag::Conflict(..)) {
                return true;
            }
            !crate::core::meta_pending::use_diag_is_pending(
                db,
                *use_,
                *idx,
                *domain,
                matches!(diag, ImportDiag::NotFound(..)),
            )
        })
        .map(|(_, diag)| diag.clone())
        .collect();
    (diags, imports.clone())
}

#[derive(Debug, Clone, Copy, PartialEq)]
pub enum ExpectedPathKind {
    /// NameDomain::TYPE
    Type,
    Function,
    /// NameDomain::TYPE
    Trait,
    /// NameDomain::VALUE
    Value,
    /// NameDomain::VALUE | NameDomain::TYPE
    Record,
    /// NameDomain::VALUE | NameDomain::TYPE
    Pat,
}
