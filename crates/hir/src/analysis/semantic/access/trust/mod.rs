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

mod ctfe;
mod reliance;

use std::collections::HashSet;

use common::{
    diagnostics::{
        CompleteDiagnostic, DiagnosticPass, GlobalErrorCode, LabelStyle, Severity, SubDiagnostic,
    },
    ingot::{Ingot, IngotKind},
    stdlib::is_embedded_builtin,
};
use rustc_hash::{FxHashMap, FxHashSet};
use salsa::SalsaValue;
use url::Url;

pub(crate) use self::ctfe::{
    DirectCall, candidate_binding_evidence, candidate_projection_evidence,
    const_selection_reliance, declaration_judged, entry_evidence, instance_ctfe_evidence,
};
use self::reliance::instance_impl_reliance;
use crate::{
    analysis::{
        HirAnalysisDb,
        diagnostics::{DiagnosticVoucher, SpannedHirAnalysisDb},
        semantic::{
            SemOrigin, SemanticInstance,
            ctfe::{IncompleteCharge, PackageEvidence, graph_unsafe_ingots},
            diagnostics::SemanticDiagnosticSpan,
        },
        ty::{trait_resolution::candidates::CandidateOrigin, ty_check::BodyOwner},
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

    /// The trust root whose policy this object checks.
    pub(super) fn root(&self) -> Ingot<'db> {
        self.root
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

    /// The unsafe code that `evidence` names, which this trust does not
    /// allow, for the code at `requesting`. One entry for each package and
    /// requesting place: `seen` holds those already reported, here and by the
    /// runtime walk, so a place reports a package once.
    pub(super) fn judge_evidence(
        &self,
        db: &'db dyn HirAnalysisDb,
        evidence: PackageEvidence<'db>,
        requesting: SemanticDiagnosticSpan<'db>,
        seen: &mut FxHashSet<(Ingot<'db>, SemanticDiagnosticSpan<'db>)>,
    ) -> Vec<UntrustedUnsafeUse<'db>> {
        evidence
            .entries(db)
            .iter()
            .filter(|reliance| !self.allows(db, reliance.author))
            .filter(|reliance| seen.insert((reliance.author, requesting.clone())))
            .map(|reliance| UntrustedUnsafeUse {
                root: self.root,
                call: requesting.clone(),
                user: reliance.user,
                site: reliance.site,
                author: reliance.author,
                through: reliance.via,
            })
            .collect()
    }

    /// A work limit is a failure of the request itself. Keep it separate
    /// from permission denials and from requests made only by the oracle.
    pub(super) fn judge_request(
        &self,
        db: &'db dyn HirAnalysisDb,
        evidence: PackageEvidence<'db>,
        requesting: SemanticDiagnosticSpan<'db>,
        seen: &mut FxHashSet<(Ingot<'db>, SemanticDiagnosticSpan<'db>)>,
        incomplete: &mut FxHashSet<SemanticDiagnosticSpan<'db>>,
    ) -> Vec<Box<dyn DiagnosticVoucher + 'db>> {
        let mut diagnostics: Vec<_> = self
            .judge_evidence(db, evidence, requesting.clone(), seen)
            .into_iter()
            .map(|used| Box::new(used) as Box<dyn DiagnosticVoucher + 'db>)
            .collect();
        if evidence.incomplete_charge(db)
            && !self.covers_reachable_unsafe(db)
            && incomplete.insert(requesting.clone())
        {
            diagnostics.push(Box::new(IncompleteTrustCheck {
                root: self.root,
                call: requesting,
                reason: evidence.incomplete_charge_reason(db),
            }));
        }
        diagnostics
    }

    /// Records the package authors already denied by `denied` for the
    /// completeness check (`FE_TRUST_ORACLE`).
    pub(super) fn record_oracle_denials(
        &self,
        db: &'db dyn HirAnalysisDb,
        denied: &FxHashSet<(Ingot<'db>, SemanticDiagnosticSpan<'db>)>,
    ) {
        use crate::analysis::semantic::ctfe::oracle;
        for (author, _) in denied {
            oracle::record_denied(author.base(db).to_string());
        }
    }

    /// The completeness check (`FE_TRUST_ORACLE`): prints, to the error
    /// stream, each package whose unsafe code evidence named while this root was
    /// checked, that is neither trusted nor in the recorded denials. It
    /// over-reports (dependencies are checked eagerly), so each line is triaged
    /// by hand.
    pub(super) fn report_unjudged(&self, db: &'db dyn HirAnalysisDb) {
        use crate::analysis::semantic::ctfe::oracle;
        for url in oracle::produced() {
            let Ok(parsed) = Url::parse(&url) else {
                continue;
            };
            let allowed = is_embedded_builtin(&parsed)
                || self.trusted.contains(&parsed)
                || !db.dependency_graph().contains_url(db, &parsed);
            if !allowed && !oracle::denied(&url) {
                eprintln!("trust-oracle: evidence names {url}, neither trusted nor denied");
            }
        }
        // An escape that received evidence is reported when the evidence names
        // a package that is neither trusted nor denied, as for the lines above:
        // evidence of a trusted or denied package owes nothing.
        for (report, authors) in oracle::escapes() {
            let owed = authors.iter().any(|url| {
                Url::parse(url).is_ok_and(|parsed| {
                    !(is_embedded_builtin(&parsed)
                        || self.trusted.contains(&parsed)
                        || !db.dependency_graph().contains_url(db, &parsed))
                        && !oracle::denied(url)
                })
            });
            if owed {
                eprintln!("{report}");
            }
        }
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

    /// Judges the unsafe code `instance` runs or relies on (including any
    /// incomplete recursive-type or projection-expansion check in
    /// `instance_impl_reliance`) at `requesting`.
    pub(super) fn judge_instance(
        &self,
        db: &'db dyn HirAnalysisDb,
        instance: SemanticInstance<'db>,
        requesting: SemanticDiagnosticSpan<'db>,
        seen: &mut FxHashSet<(Ingot<'db>, SemanticDiagnosticSpan<'db>)>,
        incomplete: &mut FxHashSet<SemanticDiagnosticSpan<'db>>,
    ) -> Vec<Box<dyn DiagnosticVoucher + 'db>> {
        let mut diagnostics: Vec<Box<dyn DiagnosticVoucher + 'db>> = Vec::new();
        let owner = instance.key(db).owner(db);
        let ingot = owner.scope().ingot(db);
        if !self.allows(db, ingot)
            && let Some(origin) = unsafe_site(db, owner)
            && seen.insert((ingot, requesting.clone()))
        {
            diagnostics.push(Box::new(UntrustedUnsafeUse {
                root: self.root,
                call: requesting.clone(),
                user: owner,
                site: TrustSite::Origin(origin),
                author: ingot,
                through: None,
            }));
        }
        diagnostics.extend(self.judge_request(
            db,
            instance_impl_reliance(db, instance),
            requesting,
            seen,
            incomplete,
        ));
        diagnostics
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

/// The unsafe code that running `owner` at all uses, whatever its body does:
/// the body of an `unsafe fn` or of a member of an `unsafe impl`, which is what
/// the impl asserts correct. It is reported as its body, as the runtime walk
/// reports it (`unsafe_site`), so a read of an overridden constant of an
/// `unsafe impl` reads the same on both routes.
pub(crate) fn unsafe_entry_site<'db>(
    db: &'db dyn HirAnalysisDb,
    owner: BodyOwner<'db>,
) -> Option<TrustSite<'db>> {
    (matches!(owner, BodyOwner::Func(func, _) if func.is_unsafe(db))
        || is_unsafe_impl_member(db, owner))
    .then_some(TrustSite::Origin(SemOrigin::Body(owner)))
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
    /// The implementation, in another package, that the compiler compared with a
    /// requirement of this one, and whose header or `where` clause ran the code.
    pub through: Option<CandidateOrigin<'db>>,
}

/// A permission check exhausted its work limit for a root that does not allow
/// every package reachable from it.
#[derive(Debug, Clone, PartialEq, Eq, Hash)]
pub struct IncompleteTrustCheck<'db> {
    /// The trust root whose permission check was incomplete.
    pub root: Ingot<'db>,
    /// The requesting site whose check exhausted its work limit.
    pub call: SemanticDiagnosticSpan<'db>,
    /// Which work limit was exhausted.
    pub reason: IncompleteCharge,
}

impl DiagnosticVoucher for IncompleteTrustCheck<'_> {
    fn to_complete(&self, db: &dyn SpannedHirAnalysisDb) -> CompleteDiagnostic {
        let (title, primary, hint) = match (
            self.reason.candidate_limit,
            self.reason.recursive_type_limit,
        ) {
            (false, true) => (
                "recursive type permission check exceeded its work limit",
                "checking this item reached too many recursive type instantiations",
                "simplify the recursive type definitions or bound how their type arguments expand",
            ),
            (true, true) => (
                "permission check exceeded its work limit",
                "checking this item reached too many candidate comparisons and recursive type instantiations",
                "simplify the bounds or recursive type definitions so expansion finishes within the limit",
            ),
            (true, false) | (false, false) => (
                "trait candidate permission check exceeded its work limit",
                "checking this requirement reached too many candidate comparisons",
                "simplify the bounds or make recursive implementation requirements decrease in size",
            ),
        };
        CompleteDiagnostic::new(
            Severity::Error,
            title.into(),
            vec![SubDiagnostic::new(
                LabelStyle::Primary,
                primary.into(),
                self.call.resolve(db),
            )],
            vec![hint.into()],
            GlobalErrorCode::new(DiagnosticPass::SemanticAccess, 19),
        )
    }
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
        let is_body = match &self.call {
            SemanticDiagnosticSpan::Origin {
                origin: SemOrigin::Body(_),
                ..
            }
            | SemanticDiagnosticSpan::Item(_)
            | SemanticDiagnosticSpan::ConstArgument { site: None, .. } => true,
            // A field has its own label within the declaration body. Keep
            // the same place key as other reads of that written type.
            SemanticDiagnosticSpan::Written(site)
            | SemanticDiagnosticSpan::ConstArgument {
                site: Some(site), ..
            } => {
                let fields = match site.scope().map(|scope| scope.item()) {
                    Some(ItemKind::Struct(s)) => s.span().fields().resolve(db),
                    Some(ItemKind::Enum(e)) => e.span().variants().resolve(db),
                    _ => None,
                };
                fields
                    .zip(primary_span.as_ref())
                    .is_some_and(|(fields, site)| {
                        fields.file == site.file && fields.range.contains_range(site.range)
                    })
            }
            _ => false,
        };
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
        let mut labels = vec![
            SubDiagnostic::new(LabelStyle::Primary, primary, primary_span),
            SubDiagnostic::new(LabelStyle::Secondary, secondary_text, secondary),
        ];
        if let SemanticDiagnosticSpan::ConstArgument { body, .. } = self.call {
            labels.push(SubDiagnostic::new(
                LabelStyle::Secondary,
                "constant argument written here".into(),
                body.span().resolve(db),
            ));
        }
        // The unsafe code ran in a header or `where` clause that the compiler
        // compared with a requirement written here.
        if let Some(implementation) = self.through {
            let (module, span) = match implementation {
                CandidateOrigin::Trait(i) => (i.top_mod(db), i.span().resolve(db)),
                CandidateOrigin::Inherent(i) => (i.top_mod(db), i.span().resolve(db)),
            };
            let owner = self.dependency_name(db, module.ingot(db).base(db));
            labels.push(SubDiagnostic::new(
                LabelStyle::Secondary,
                format!(
                    "this implementation in `{owner}` is compared with the requirement here; its header or `where` clause uses unsafe code in `{name}`"
                ),
                span,
            ));
        }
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
