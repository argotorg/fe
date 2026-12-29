//! Use-based trust for the unsafe code of dependencies.
//!
//! An ingot's unsafe code is trusted when the ingot is the user's own code
//! (a trust root), the embedded `core` or `std`, or a dependency that a
//! trusted ingot declares with `allow_unsafe = true`. A package is not `core`
//! or `std` because its manifest says so. Only use counts: the semantic access
//! walk starts from the bodies of a trust root's modules, follows calls into
//! every ingot, including indexing's generated `locate` calls and the bodies
//! of the contracts a body creates, and reports an untrusted ingot's unsafe
//! code, an `unsafe` block, an `unsafe fn` or a method of an `unsafe impl`,
//! at the call in the user's code that first reaches it. An untrusted ingot's safe API stays
//! usable without trust.
//!
//! This is build policy, not typing: whether a caller builds depends on what
//! the dependency's bodies contain, but nothing it means does.
use std::collections::{HashMap, HashSet};

use common::{
    diagnostics::{
        CompleteDiagnostic, DiagnosticPass, GlobalErrorCode, LabelStyle, Severity, SubDiagnostic,
    },
    ingot::{Ingot, IngotKind},
    stdlib::is_embedded_builtin,
};
use salsa::SalsaValue;
use url::Url;

use crate::{
    analysis::{
        HirAnalysisDb,
        diagnostics::{DiagnosticVoucher, SpannedHirAnalysisDb},
        semantic::{SemOrigin, diagnostics::SemanticDiagnosticSpan},
        ty::ty_check::BodyOwner,
    },
    hir_def::{BlockKind, Expr, ItemKind, Partial, TopLevelMod},
};

/// The ingots whose unsafe code may run, for a walk from a trust root.
pub(crate) struct UnsafeTrust {
    trusted: HashSet<Url>,
}

impl UnsafeTrust {
    /// The trust for a walk from `top_mod`, if its ingot is a trust root. A
    /// walk from an embedded library reaches only `core` and `std`, which need
    /// no trust, so it does not read the dependency graph.
    pub(crate) fn for_root(db: &dyn HirAnalysisDb, top_mod: TopLevelMod<'_>) -> Option<Self> {
        let base = top_mod.ingot(db).base(db);
        if is_embedded_builtin(base) {
            return None;
        }
        let graph = db.dependency_graph();
        graph.is_trust_root(db, base).then(|| Self {
            trusted: graph.trusted_ingots_for(db, base),
        })
    }

    fn allows(&self, db: &dyn HirAnalysisDb, ingot: Ingot<'_>) -> bool {
        // A package is not `core` or `std` because its manifest says so: the
        // embedded libraries and the checked root's trusted dependencies are
        // determined by URL scheme and the dependency graph.
        let url = ingot.base(db);
        ingot.kind(db) == IngotKind::StandAlone
            || is_embedded_builtin(url)
            || self.trusted.contains(url)
            || !db.dependency_graph().contains_url(db, url)
    }

    /// The untrusted ingot and unsafe code `owner` runs, when its ingot (or any
    /// contributing quotation ingot for a derived impl member or nested body)
    /// is not trusted.
    pub(crate) fn untrusted_site<'db>(
        &self,
        db: &'db dyn HirAnalysisDb,
        owner: BodyOwner<'db>,
    ) -> Option<(Ingot<'db>, SemOrigin<'db>)> {
        let owner_ingot = owner.scope().ingot(db);
        let mut untrusted_ingot = (!self.allows(db, owner_ingot)).then_some(owner_ingot);
        if untrusted_ingot.is_none() {
            let mut cur = owner.scope().parent(db);
            while let Some(scope) = cur {
                if let crate::hir_def::scope_graph::ScopeId::Item(item) = scope {
                    let contributors = match item {
                        ItemKind::ImplTrait(impl_trait) => {
                            crate::core::generation::derive_contributors(db, impl_trait)
                        }
                        ItemKind::Mod(m) => crate::core::generation::module_contributors(db, m),
                        _ => None,
                    };
                    if let Some(contributors) = contributors {
                        for contributor in &contributors {
                            if let Some(ingot) = db
                                .workspace()
                                .containing_ingot(db, contributor.quote_file.clone())
                                && !self.allows(db, ingot)
                            {
                                untrusted_ingot = Some(ingot);
                                break;
                            }
                        }
                        if untrusted_ingot.is_some() {
                            break;
                        }
                    }
                }
                cur = scope.parent(db);
            }
        }
        let untrusted_ingot = untrusted_ingot?;
        unsafe_site(db, owner).map(|site| (untrusted_ingot, site))
    }
}

/// Returns whether `owner` sits inside a derived `impl` that has recorded
/// derive-plan contributors (so an embedded builtin without derived
/// contributors can fast-path without reading the dependency graph).
fn owner_has_derive_contributors<'db>(db: &'db dyn HirAnalysisDb, owner: BodyOwner<'db>) -> bool {
    if owner.scope().top_mod(db).stage(db) != common::ingot::Stage::Prepared {
        return false;
    }
    let mut cur = owner.scope().parent(db);
    while let Some(scope) = cur {
        if let crate::hir_def::scope_graph::ScopeId::Item(item) = scope {
            match item {
                ItemKind::ImplTrait(impl_trait) if impl_trait.derive_request_key(db).is_some() => {
                    return true;
                }
                ItemKind::Mod(m) if m.generate_request_key(db).is_some() => {
                    return true;
                }
                _ => {}
            }
        }
        cur = scope.parent(db);
    }
    false
}

pub(crate) const CTFE_TRUST_ERROR_FRAGMENT: &str =
    "uses unsafe code during compile-time evaluation";

/// Checks whether compile-time evaluation of `owner` is permitted under the
/// enclosing trust roots' `allow_unsafe` grants.
///
/// Embedded builtins (`core`, `std`) without derived contributors short-circuit
/// before reading the dependency graph so stdlib queries stay decoupled from
/// user workspace configuration.
pub(crate) fn check_ctfe_owner_trust<'db>(
    db: &'db dyn HirAnalysisDb,
    root: Ingot<'db>,
    owner: BodyOwner<'db>,
) -> Result<(), String> {
    let owner_ingot = owner.scope().ingot(db);
    if is_embedded_builtin(owner_ingot.base(db)) && !owner_has_derive_contributors(db, owner) {
        return Ok(());
    }
    let trust = UnsafeTrust {
        trusted: db.dependency_graph().trusted_ingots_for(db, root.base(db)),
    };
    if let Some((untrusted_ingot, _)) = trust.untrusted_site(db, owner) {
        let name = ingot_name(db, untrusted_ingot.base(db));
        return Err(format!(
            "package `{name}` {CTFE_TRUST_ERROR_FRAGMENT}, which is not allowed for this package"
        ));
    }
    Ok(())
}

/// Interned, sorted, deduplicated package URLs whose unsafe constants were
/// reached during evaluation or inference.
#[salsa::interned]
#[derive(Debug)]
struct UnsafeConstPackages<'db> {
    #[returns(ref)]
    packages: Vec<Url>,
}

/// Copyable handle to the unsafe-constant packages observed during a query.
#[derive(Clone, Copy, Debug, Default, PartialEq, Eq, Hash, SalsaValue)]
pub(crate) struct UnsafeConstEvidence<'db>(Option<UnsafeConstPackages<'db>>);

impl<'db> UnsafeConstEvidence<'db> {
    pub(crate) const EMPTY: Self = Self(None);

    pub(crate) fn is_empty(self) -> bool {
        self.0.is_none()
    }

    pub(crate) fn as_slice(self, db: &'db dyn HirAnalysisDb) -> &'db [Url] {
        self.0.map_or(&[], |set| set.packages(db).as_slice())
    }

    pub(crate) fn single(db: &'db dyn HirAnalysisDb, url: Url) -> Self {
        Self(Some(UnsafeConstPackages::new(db, vec![url])))
    }

    pub(crate) fn from_urls(db: &'db dyn HirAnalysisDb, mut urls: Vec<Url>) -> Self {
        if urls.is_empty() {
            return Self::EMPTY;
        }
        urls.sort();
        urls.dedup();
        Self(Some(UnsafeConstPackages::new(db, urls)))
    }

    pub(crate) fn union(self, db: &'db dyn HirAnalysisDb, other: Self) -> Self {
        match (self.0, other.0) {
            (None, _) => other,
            (_, None) => self,
            (Some(a), Some(b)) if a == b => self,
            (Some(a), Some(b)) => {
                let mut merged = a.packages(db).clone();
                merged.extend(b.packages(db).iter().cloned());
                Self::from_urls(db, merged)
            }
        }
    }
}

/// Combined non-accumulated observations propagated monotonically alongside
/// tracked query results so Salsa fixpoint iteration never hits accumulator
/// restrictions.
#[derive(Clone, Copy, Debug, Default, PartialEq, Eq, Hash, SalsaValue)]
pub(crate) struct EvalObservations<'db> {
    pub(crate) unsafe_consts: UnsafeConstEvidence<'db>,
    pub(crate) method_fallbacks: crate::core::generation::MethodFallbackEvidence<'db>,
}

impl<'db> EvalObservations<'db> {
    pub(crate) const EMPTY: Self = Self {
        unsafe_consts: UnsafeConstEvidence::EMPTY,
        method_fallbacks: crate::core::generation::MethodFallbackEvidence::EMPTY,
    };

    pub(crate) fn is_empty(self) -> bool {
        self.unsafe_consts.is_empty() && self.method_fallbacks.is_empty()
    }

    pub(crate) fn with_unsafe_const(self, db: &'db dyn HirAnalysisDb, url: Url) -> Self {
        Self {
            unsafe_consts: self
                .unsafe_consts
                .union(db, UnsafeConstEvidence::single(db, url)),
            method_fallbacks: self.method_fallbacks,
        }
    }

    pub(crate) fn with_method_fallback(
        self,
        db: &'db dyn HirAnalysisDb,
        entry: crate::core::generation::MethodFallback,
    ) -> Self {
        Self {
            unsafe_consts: self.unsafe_consts,
            method_fallbacks: self.method_fallbacks.union(
                db,
                crate::core::generation::MethodFallbackEvidence::single(db, entry),
            ),
        }
    }

    pub(crate) fn union(self, db: &'db dyn HirAnalysisDb, other: Self) -> Self {
        Self {
            unsafe_consts: self.unsafe_consts.union(db, other.unsafe_consts),
            method_fallbacks: self.method_fallbacks.union(db, other.method_fallbacks),
        }
    }
}

/// Returns the non-builtin dependency package URL if `owner` directly executes
/// unsafe code.
pub(crate) fn direct_unsafe_const_package<'db>(
    db: &'db dyn HirAnalysisDb,
    owner: BodyOwner<'db>,
) -> Option<Url> {
    let ingot = owner.scope().ingot(db);
    if ingot.kind(db) == IngotKind::StandAlone || is_embedded_builtin(ingot.base(db)) {
        return None;
    }
    unsafe_site(db, owner).map(|_| ingot.base(db).clone())
}

fn check_unsafe_const_urls_trust<'db>(
    db: &'db dyn HirAnalysisDb,
    root: Ingot<'db>,
    urls: &[Url],
) -> Result<(), String> {
    if urls.is_empty() {
        return Ok(());
    }
    let graph = db.dependency_graph();
    let trusted = graph.trusted_ingots_for(db, root.base(db));
    for url in urls {
        if graph.contains_url(db, url) && !trusted.contains(url) {
            let name = ingot_name(db, url);
            return Err(format!(
                "package `{name}` {CTFE_TRUST_ERROR_FRAGMENT}, which is not allowed for this package"
            ));
        }
    }
    Ok(())
}

pub(crate) fn check_observed_unsafe_trust<'db>(
    db: &'db dyn HirAnalysisDb,
    root: Ingot<'db>,
    observations: EvalObservations<'db>,
) -> Result<(), String> {
    check_unsafe_const_urls_trust(db, root, observations.unsafe_consts.as_slice(db))
}

pub(crate) fn check_inference_trust<'db>(
    db: &'db dyn HirAnalysisDb,
    root: Ingot<'db>,
    owner: BodyOwner<'db>,
) -> Result<(), String> {
    // The embedded libraries cannot depend on the requesting package.
    if is_embedded_builtin(owner.scope().ingot(db).base(db))
        && !owner_has_derive_contributors(db, owner)
    {
        return Ok(());
    }
    let uses = crate::analysis::ty::ty_check::inferred_unsafe_constants(db, owner);
    check_unsafe_const_urls_trust(db, root, uses)
}

/// Where `owner`'s body runs unsafe code: all of it, for an `unsafe fn` or
/// a method of an `unsafe impl`, whose body is what the impl asserts correct,
/// or its first `unsafe` block.
fn unsafe_site<'db>(db: &'db dyn HirAnalysisDb, owner: BodyOwner<'db>) -> Option<SemOrigin<'db>> {
    let body = owner.body(db)?;
    if let BodyOwner::Func(func, _) = owner
        && (func.is_unsafe(db)
            || matches!(
                func.scope().parent_item(db),
                Some(ItemKind::ImplTrait(impl_trait)) if impl_trait.is_unsafe(db)
            ))
    {
        return Some(SemOrigin::Body(owner));
    }
    body.exprs(db).iter().find_map(|(expr, data)| {
        matches!(data, Partial::Present(Expr::Block(_, BlockKind::Unsafe)))
            .then_some(SemOrigin::Expr(expr))
    })
}

/// A call in the user's code reaches unsafe code in a dependency that no
/// trusted ingot allows to use it.
#[derive(Debug, Clone, PartialEq, Eq, Hash)]
pub(super) struct UntrustedUnsafeUse<'db> {
    /// The trust root whose code makes the call.
    pub root: Ingot<'db>,
    /// The untrusted ingot responsible for the unsafe code (the callee's ingot
    /// or the untrusted derive-provider contributor ingot).
    pub untrusted_ingot: Ingot<'db>,
    /// The call in the trust root's code.
    pub call: SemanticDiagnosticSpan<'db>,
    /// The function whose body holds the unsafe code.
    pub user: BodyOwner<'db>,
    pub site: SemOrigin<'db>,
}

impl DiagnosticVoucher for UntrustedUnsafeUse<'_> {
    fn to_complete(&self, db: &dyn SpannedHirAnalysisDb) -> CompleteDiagnostic {
        let ingot = self.untrusted_ingot;
        let name = self.dependency_name(db, ingot.base(db));
        let site = SemanticDiagnosticSpan::Origin {
            owner: self.user,
            origin: self.site,
        };
        CompleteDiagnostic::new(
            Severity::Error,
            format!("call reaches unsafe code in `{name}`, which is not allowed to use it"),
            vec![
                SubDiagnostic::new(
                    LabelStyle::Primary,
                    format!("this call reaches unsafe code in `{name}`"),
                    self.call.resolve(db),
                ),
                SubDiagnostic::new(
                    LabelStyle::Secondary,
                    format!("unsafe code in `{name}`"),
                    site.resolve(db),
                ),
            ],
            vec![self.fix(db, ingot, &name)],
            GlobalErrorCode::new(DiagnosticPass::SemanticAccess, 15),
        )
    }
}

impl UntrustedUnsafeUse<'_> {
    /// How the depending package names `target`: the root's `[dependencies]`
    /// entry when the root depends on it directly, otherwise the alias used by
    /// a dependent reachable from the root, and only then the name in
    /// `target`'s own manifest.
    fn dependency_name(&self, db: &dyn SpannedHirAnalysisDb, target: &Url) -> String {
        let graph = db.dependency_graph();
        let root = self.root.base(db);
        let mut direct_aliases: Vec<String> = graph
            .direct_dependencies(db, root)
            .into_iter()
            .filter(|(_, dependency)| dependency == target)
            .map(|(alias, _)| alias.to_string())
            .collect();
        direct_aliases.sort();
        if let Some(alias) = direct_aliases.into_iter().next() {
            return alias;
        }
        let reachable = graph.reachable_ingots_for(db, root);
        let mut granting_aliases = Vec::new();
        let mut all_aliases = Vec::new();
        for (dependent, alias, allows) in graph.dependent_aliases(db, target) {
            if !reachable.contains(&dependent) {
                continue;
            }
            let alias = alias.to_string();
            if allows {
                granting_aliases.push(alias.clone());
            }
            all_aliases.push(alias);
        }
        let mut aliases = if granting_aliases.is_empty() {
            all_aliases
        } else {
            granting_aliases
        };
        aliases.sort();
        aliases.dedup();
        if let Some(alias) = aliases.into_iter().next() {
            return alias;
        }
        ingot_name(db, target)
    }

    /// How to trust `ingot`: allow it where the root depends on it, or trust
    /// a dependent that already allows it.
    fn fix(&self, db: &dyn SpannedHirAnalysisDb, ingot: Ingot<'_>, name: &str) -> String {
        let graph = db.dependency_graph();
        let dependents = graph.dependent_aliases(db, ingot.base(db));
        let root = self.root.base(db);
        if dependents.iter().any(|(dependent, _, _)| dependent == root) {
            return format!(
                "to trust `{name}`, add `allow_unsafe = true` to its entry under `[dependencies]` in fe.toml"
            );
        }
        let reachable = graph.reachable_ingots_for(db, root);
        let trusted = graph.trusted_ingots_for(db, root);
        let mut allowing_aliases: HashMap<Url, String> = HashMap::new();
        for (dependent, alias, allows) in dependents {
            if !allows || !reachable.contains(&dependent) || trusted.contains(&dependent) {
                continue;
            }
            let alias = alias.to_string();
            allowing_aliases
                .entry(dependent)
                .and_modify(|best| {
                    if alias < *best {
                        *best = alias.clone();
                    }
                })
                .or_insert(alias);
        }
        let mut vouchers: Vec<_> = allowing_aliases
            .into_iter()
            .map(|(dependent, alias)| {
                // The name that this dependent gives the package under the edge
                // that allows unsafe use: two reachable packages, or two edges
                // from the same dependent, can use different aliases.
                format!(
                    "`{}` allows `{alias}`",
                    self.dependency_name(db, &dependent)
                )
            })
            .collect();
        vouchers.sort();
        vouchers.dedup();
        if vouchers.is_empty() {
            format!(
                "`{name}` is trusted once an ingot you trust depends on it with `allow_unsafe = true`, \
                 or once you add it to `[dependencies]` with `allow_unsafe = true`"
            )
        } else {
            format!(
                "{} to use unsafe code but is not trusted itself; \
                 trust it with `allow_unsafe = true` where you depend on it",
                vouchers.join(", ")
            )
        }
    }
}

fn ingot_name(db: &dyn HirAnalysisDb, url: &Url) -> String {
    db.workspace()
        .containing_ingot(db, url.clone())
        .and_then(|ingot| ingot.config(db).as_ref()?.metadata.name.clone())
        .map_or_else(|| url.to_string(), |name| name.to_string())
}
