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
//! at the call in the user's code that first reaches it. An `unsafe impl` of
//! an untrusted ingot is also unsafe code where code that runs relies on it,
//! whether or not a method of it is called (see `relied_unsafe_impls`). An
//! untrusted ingot's safe API stays usable without trust.
//!
//! This is build policy, not typing: whether a caller builds depends on what
//! the dependency's bodies contain, but nothing it means does.

mod reliance;

use std::collections::HashSet;

use common::{
    diagnostics::{
        CompleteDiagnostic, DiagnosticPass, GlobalErrorCode, LabelStyle, Severity, SubDiagnostic,
    },
    ingot::{Ingot, IngotKind},
    stdlib::is_embedded_builtin,
};
use rustc_hash::FxHashMap;
use salsa::SalsaValue;
use url::Url;

use self::reliance::instance_impl_reliance;
use crate::{
    analysis::{
        HirAnalysisDb,
        diagnostics::{DiagnosticVoucher, SpannedHirAnalysisDb},
        semantic::{
            SemOrigin, SemanticInstance, ctfe::graph_unsafe_ingots,
            diagnostics::SemanticDiagnosticSpan,
        },
        ty::ty_check::BodyOwner,
    },
    hir_def::{BlockKind, Expr, ImplTrait, ItemKind, Partial, TopLevelMod},
    span::LazySpan,
};

/// The ingots whose unsafe code may run, for a walk from a trust root.
pub(super) struct UnsafeTrust<'db> {
    trusted: HashSet<Url>,
    root: Ingot<'db>,
}

impl<'db> UnsafeTrust<'db> {
    /// The trust for a walk from `top_mod`, if its ingot is a trust root. A
    /// walk from an embedded library reaches only `core` and `std`, which need
    /// no trust, so it does not read the dependency graph.
    pub(super) fn for_root(db: &'db dyn HirAnalysisDb, top_mod: TopLevelMod<'db>) -> Option<Self> {
        let root = top_mod.ingot(db);
        if is_embedded_builtin(root.base(db)) {
            return None;
        }
        let graph = db.dependency_graph();
        graph
            .is_trust_root(db, root.base(db))
            .then(|| Self::for_explicit_root(db, root))
    }

    /// The trust for a walk from `root`, whether or not `root` is a trust
    /// root of the build.
    pub(super) fn for_explicit_root(db: &'db dyn HirAnalysisDb, root: Ingot<'db>) -> Self {
        Self {
            trusted: db.dependency_graph().trusted_ingots_for(db, root.base(db)),
            root,
        }
    }

    /// When every package reachable from this root that contains unsafe code is
    /// allowed, no author the root can reach can produce a denial.
    pub(super) fn covers_reachable_unsafe(&self, db: &'db dyn HirAnalysisDb) -> bool {
        let graph = db.dependency_graph();
        let unsafe_ingots = graph_unsafe_ingots(db, graph);
        let workspace = db.workspace();
        graph
            .reachable_ingots_for(db, self.root.base(db))
            .iter()
            .all(|url| {
                is_embedded_builtin(url)
                    || self.trusted.contains(url)
                    || workspace
                        .containing_ingot(db, url.clone())
                        .is_some_and(|ingot| !unsafe_ingots.contains(&ingot))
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

    /// The `unsafe impl`s of untrusted ingots that `instance` relies on: the
    /// root-independent `instance_impl_reliance`, less what the root trusts.
    fn relied_unsafe_impls(
        &self,
        db: &'db dyn HirAnalysisDb,
        instance: SemanticInstance<'db>,
    ) -> Vec<ImplTrait<'db>> {
        instance_impl_reliance(db, instance)
            .entries(db)
            .iter()
            .filter(|reliance| !self.allows(db, reliance.author))
            .filter_map(|reliance| match reliance.site {
                TrustSite::UnsafeImpl(implementation) => Some(implementation),
                TrustSite::Origin(_) => None,
            })
            .collect()
    }

    /// The unsafe code `instance` runs, or relies on, when an untrusted ingot
    /// wrote it, each with that ingot: the unsafe code of its owner, then each
    /// `unsafe impl` it relies on. A method of an `unsafe impl` is reported as
    /// that, so a call gets one error for each ingot.
    pub(super) fn untrusted_sites(
        &self,
        db: &'db dyn HirAnalysisDb,
        instance: SemanticInstance<'db>,
    ) -> Vec<(TrustSite<'db>, Ingot<'db>)> {
        let owner = instance.key(db).owner(db);
        let ingot = owner.scope().ingot(db);
        let own = (!self.allows(db, ingot))
            .then(|| unsafe_site(db, owner))
            .flatten()
            .map(|site| (TrustSite::Origin(site), ingot));
        own.into_iter()
            .chain(
                self.relied_unsafe_impls(db, instance)
                    .into_iter()
                    .map(|implementation| {
                        (
                            TrustSite::UnsafeImpl(implementation),
                            implementation.top_mod(db).ingot(db),
                        )
                    }),
            )
            .collect()
    }
}

/// Where `owner`'s body runs unsafe code: all of it, for an `unsafe fn` or
/// a member of an `unsafe impl`, a method or the value of a constant, whose
/// body is what the impl asserts correct, or its first `unsafe` block.
fn unsafe_site<'db>(db: &'db dyn HirAnalysisDb, owner: BodyOwner<'db>) -> Option<SemOrigin<'db>> {
    let body = owner.body(db)?;
    if matches!(owner, BodyOwner::Func(func, _) if func.is_unsafe(db))
        || is_unsafe_impl_member(db, owner)
    {
        return Some(SemOrigin::Body(owner));
    }
    body.exprs(db).iter().find_map(|(expr, data)| {
        matches!(data, Partial::Present(Expr::Block(_, BlockKind::Unsafe)))
            .then_some(SemOrigin::Expr(expr))
    })
}

/// The `unsafe impl` that `owner` is a method of, or whose associated
/// constant `owner` is the value of.
fn unsafe_impl_of_member<'db>(
    db: &'db dyn HirAnalysisDb,
    owner: BodyOwner<'db>,
) -> Option<ImplTrait<'db>> {
    match owner {
        BodyOwner::Func(func, _) => match func.scope().parent_item(db) {
            Some(ItemKind::ImplTrait(impl_trait)) if impl_trait.is_unsafe(db) => Some(impl_trait),
            _ => None,
        },
        BodyOwner::AnonConstBody { body, .. } => match body.scope().parent_item(db) {
            Some(ItemKind::ImplTrait(impl_trait))
                if impl_trait.is_unsafe(db)
                    && impl_trait
                        .hir_consts(db)
                        .iter()
                        .any(|assoc| assoc.value == Partial::Present(body)) =>
            {
                Some(impl_trait)
            }
            _ => None,
        },
        _ => None,
    }
}

/// Whether `owner` is a method of an `unsafe impl`, or the value of one of
/// its associated constants.
fn is_unsafe_impl_member<'db>(db: &'db dyn HirAnalysisDb, owner: BodyOwner<'db>) -> bool {
    unsafe_impl_of_member(db, owner).is_some()
}

/// What untrusted unsafe code a site reaches or relies on.
#[derive(Clone, Copy, Debug, PartialEq, Eq, Hash, SalsaValue)]
pub enum TrustSite<'db> {
    Origin(SemOrigin<'db>),
    UnsafeImpl(ImplTrait<'db>),
}

/// A call in the user's code reaches unsafe code in a dependency that no
/// trusted ingot allows to use it.
#[derive(Debug, Clone, PartialEq, Eq, Hash)]
pub struct UntrustedUnsafeUse<'db> {
    /// The trust root whose code makes the call.
    pub root: Ingot<'db>,
    /// The call in the trust root's code.
    pub call: SemanticDiagnosticSpan<'db>,
    /// The function whose body holds the unsafe code, or that relies on the
    /// `unsafe impl`.
    pub user: BodyOwner<'db>,
    pub site: TrustSite<'db>,
    /// The untrusted ingot that wrote the unsafe code.
    pub author: Ingot<'db>,
}

impl DiagnosticVoucher for UntrustedUnsafeUse<'_> {
    fn to_complete(&self, db: &dyn SpannedHirAnalysisDb) -> CompleteDiagnostic {
        let ingot = self.author;
        let name = self.dependency_name(db, ingot.base(db));
        let (secondary_text, secondary) = match self.site {
            TrustSite::Origin(origin) => (
                format!("unsafe code in `{name}`"),
                SemanticDiagnosticSpan::Origin {
                    owner: self.user,
                    origin,
                }
                .resolve(db),
            ),
            TrustSite::UnsafeImpl(implementation) => (
                format!("`unsafe impl` that `{name}` wrote"),
                implementation.span().resolve(db),
            ),
        };
        let primary_span = self.call.resolve(db);
        let is_body = matches!(
            &self.call,
            SemanticDiagnosticSpan::Origin {
                origin: SemOrigin::Body(_),
                ..
            }
        );
        let subject = if is_body { "body" } else { "call" };
        let (title, primary) = match self.site {
            TrustSite::Origin(_) => (
                format!(
                    "{subject} reaches unsafe code in `{name}`, which is not allowed to use it"
                ),
                format!("this {subject} reaches unsafe code in `{name}`"),
            ),
            TrustSite::UnsafeImpl(_) => (
                format!(
                    "{subject} relies on an `unsafe impl` that `{name}` wrote, which is not allowed to use unsafe code"
                ),
                format!("this {subject} relies on an `unsafe impl` of `{name}`"),
            ),
        };
        let labels = vec![
            SubDiagnostic::new(LabelStyle::Primary, primary, primary_span),
            SubDiagnostic::new(LabelStyle::Secondary, secondary_text, secondary),
        ];
        CompleteDiagnostic::new(
            Severity::Error,
            title,
            labels,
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
        let mut allowing_aliases: FxHashMap<Url, String> = FxHashMap::default();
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
