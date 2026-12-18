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

use crate::analysis::ty::trait_resolution::candidates::CandidateOrigin;
use crate::hir_def::HirIngot;
use crate::semantic::{field_graph_growth, param_env};
use crate::{
    analysis::{
        HirAnalysisDb,
        diagnostics::{DiagnosticVoucher, SpannedHirAnalysisDb},
        name_resolution::path_resolver::inherent_const_candidates,
        semantic::{
            SConst, SExpr, SStmtKind, SemOrigin, SemanticInstance, SemanticInstanceKey,
            ctfe::{
                CtfeConfig, EvidenceBuilder, IncompleteCharge, PackageEvidence, Reliance,
                eval_const_ref, force_const_term_value, graph_unsafe_impl_ingots,
                graph_unsafe_ingots, instance_in_embedded_libraries, within_embedded_libraries,
            },
            diagnostics::SemanticDiagnosticSpan,
            instantiated_effect_env,
        },
        ty::{
            adt_def::{AdtCycleMember, AdtDef, AdtRef, instantiate_adt_field_shape},
            assoc_const::ConstLookupKind,
            const_ty::{
                ConstTyData, ConstTyId, ProjectionName, RecordedTerm, closed_parts_evidence,
                written_body_closed_parts_evidence,
            },
            evidence::{Evidence, EvidenceId, instance_evidence, prove},
            msg_variant_item_abi_evidence,
            normalize::normalize_ty_preserving_validity,
            subst::substitute_complete,
            trait_def::{ImplementorOrigin, TraitInstId, resolve_trait_impl_instance},
            trait_lower::{impl_declaration_obligations, lower_impl_trait_header},
            trait_resolution::{
                PredicateListId, Selection, TraitSolveCx,
                candidates::{
                    MemberName, Pattern, candidate_charge, inherent_candidate_charge, pin_charge,
                },
                constraint::collect_constraints,
            },
            ty_check::{
                BodyOwner, ConstRef, Members, TypedBody, WrittenConst, WrittenSource,
                body_requirement_evidence, contract_slot_bodies, declaration_const_evaluations,
                declaration_evaluation_evidence, declaration_goals, declared_requirement_evidence,
                default_owns_projection, default_written_requirements, func_declared_bounds,
                generic_default_evaluations, infer_body, is_candidate_header_body,
                member_requirements, msg_variant_hir_impl, recv_arm_resolution,
                where_predicate_bodies, written_const_span, written_consts_in,
                written_projection_sites, written_trait_defaults, written_type_consts,
                written_type_projected, written_type_trust_goals,
            },
            ty_def::{TyData, TyFlags, TyId},
            ty_lower::CompleteSubst,
            visitor::{TyVisitable, TyVisitor, collect_flags, walk_ty},
        },
    },
    hir_def::{
        BlockKind, CallableDef, Expr, ExprId, GenericParamOwner, IdentId, ImplTrait, ItemKind,
        Partial, TopLevelMod,
    },
    span::{DynLazySpan, LazySpan},
    visitor::ItemMember,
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

/// A direct expression edge from a body whose own requirements are judged here.
pub(super) type DirectCall<'db> = (SemanticInstanceKey<'db>, ExprId);

type TrustEntry<'db> = (
    SemOrigin<'db>,
    PackageEvidence<'db>,
    Option<DeclaredIn<'db>>,
);

pub(super) fn instance_ctfe_evidence<'db>(
    db: &'db dyn HirAnalysisDb,
    instance: SemanticInstance<'db>,
    incoming: Option<DirectCall<'db>>,
) -> &'db (Vec<TrustEntry<'db>>, PackageEvidence<'db>) {
    let result = instance_ctfe_evidence_cached(db, instance, incoming);
    if crate::analysis::semantic::ctfe::oracle::enabled() {
        for &(_, evidence, _) in &result.0 {
            evidence.record_for_oracle(db);
        }
        result.1.record_for_oracle(db);
    }
    result
}

/// The unsafe code that the compile-time evaluations `instance` makes use,
/// each with the place that asks for the value, whoever the checked root is:
/// - the constants its body names (`SConst::Ref`), which the machine runs
///   when the value is needed;
/// - the evaluations of its typing (array lengths, constants in patterns and
///   in const predicates), recorded on its typed body.
///
/// Only an evaluation that finished with a value counts: a failure is already
/// an error, and a blocked value is judged where it is forced later. An
/// unexecuted branch of a constant's body contributes nothing.
#[salsa::tracked(returns(ref))]
fn instance_ctfe_evidence_cached<'db>(
    db: &'db dyn HirAnalysisDb,
    instance: SemanticInstance<'db>,
    incoming: Option<DirectCall<'db>>,
) -> (Vec<TrustEntry<'db>>, PackageEvidence<'db>) {
    if graph_unsafe_ingots(db, db.dependency_graph()).is_empty() {
        return (Vec::new(), PackageEvidence::default());
    }
    let mut found = Vec::new();
    // Admission folds constants, so they are found before it.
    for stmt in instance
        .body(db)
        .blocks
        .iter()
        .flat_map(|block| &block.stmts)
    {
        if let SStmtKind::Assign {
            expr: SExpr::Const(SConst::Ref(constant)),
            ..
        } = &stmt.kind
        {
            let evaluated = eval_const_ref(db, *constant);
            // Whatever the evaluation ends in, it ran what it ran.
            if !evaluated.evidence.is_empty() {
                // The package that declares the constant judges what its
                // declaration's own check judges (`DeclaredIn`); the rest
                // belongs to this use.
                let owner = constant.instance(db).owner(db);
                let declared_in = DeclaredIn {
                    ingot: owner.scope().ingot(db),
                    judged_with: owner
                        .body(db)
                        .and_then(|body| body.scope().parent_item(db))
                        .map_or(JudgedWith::Never, JudgedWith::Item),
                };
                found.push((stmt.origin, evaluated.evidence, Some(declared_in)));
            }
        }
    }
    found.extend(lowering_entries(db, instance));
    let mut forwarded = EvidenceBuilder::default();
    found.extend(selected_impl_declaration_entries(
        db,
        instance,
        incoming,
        &mut forwarded,
    ));
    (found, forwarded.finish(db))
}

/// The evaluations made while typing `instance`'s body and lowering the types
/// it uses, each with the place that asked for the value: what its typing
/// evaluated, and the constants written in the types it uses, which
/// evaluation runs where the types are used.
fn lowering_entries<'db>(
    db: &'db dyn HirAnalysisDb,
    instance: SemanticInstance<'db>,
) -> Vec<(
    SemOrigin<'db>,
    PackageEvidence<'db>,
    Option<DeclaredIn<'db>>,
)> {
    let mut found = Vec::new();
    let key = instance.key(db);
    let typed_body = key.typed_body(db);
    found.extend(
        typed_body
            .ctfe_evidence()
            .iter()
            .map(|&(origin, evidence)| (origin, evidence, None)),
    );
    let origin = SemOrigin::Body(key.owner(db));
    // The evaluations that discharging the requirements of the body and of
    // the types it uses made.
    found.extend(
        body_requirement_evidence(db, key.owner(db))
            .iter()
            .map(|&(origin, evidence)| (origin, evidence, None)),
    );
    for item in written_sources(db, key.owner(db)).1 {
        let mut used = EvidenceBuilder::default();
        let members = declared_members(db, key.owner(db), item);
        for (_, evidence) in declared_requirement_evidence(db, item, members) {
            used.union(db, evidence);
        }
        let evidence = used.finish(db);
        if !evidence.is_empty() {
            // The types written in a declaration, or inside a body, are judged
            // where they are written. The walk leaves these entries out for the
            // checked package, which judges them from its own items.
            let declared_in = Some(DeclaredIn {
                ingot: item.top_mod(db).ingot(db),
                judged_with: JudgedWith::Item(item),
            });
            found.push((origin, evidence, declared_in));
        }
    }
    let reads = projected_assoc_ty_reads(db, key, typed_body);
    let (written_consts, truncated) = written_consts_of(db, key, typed_body);
    if truncated {
        let mut incomplete = EvidenceBuilder::default();
        incomplete.mark_incomplete_recursive_type();
        found.push((origin, incomplete.finish(db), None));
    }
    for written in written_consts.into_iter().chain(reads.consts) {
        let evidence = written_const_evidence(db, &written);
        if !evidence.is_empty() {
            // The package that wrote it judges a closed constant of its own
            // declaration where it is declared.
            let declared_in = written.source.map(|source| DeclaredIn::written(db, source));
            found.push((origin, evidence, declared_in));
        }
    }
    // A constant that the body names by path writes its value in its own
    // declaration. Its closed parts are the same for every argument, so a use
    // with abstract arguments, which evaluates nothing, reads them too.
    for const_ref in typed_body.const_refs() {
        let (item, body, expected) = match const_ref {
            ConstRef::Const(_) => continue,
            ConstRef::InherentConst(use_) => {
                let impl_ = use_.impl_();
                let Some(constant) = impl_
                    .assoc_consts(db)
                    .find(|constant| constant.name(db) == Some(use_.name()))
                else {
                    continue;
                };
                let (Some(body), Some(expected)) = (constant.value_body(db), constant.ty(db))
                else {
                    continue;
                };
                (ItemKind::Impl(impl_), body, expected)
            }
            ConstRef::TraitConst { .. } => {
                let Some((body, expected, ..)) = const_ref.trait_const_body(db) else {
                    continue;
                };
                let Some(item @ ItemKind::Trait(_)) = body.scope().parent_item(db) else {
                    continue;
                };
                (item, body, expected)
            }
        };
        let evidence = written_body_closed_parts_evidence(db, body, expected);
        if !evidence.is_empty() {
            found.push((
                origin,
                evidence,
                Some(DeclaredIn {
                    ingot: item.top_mod(db).ingot(db),
                    judged_with: JudgedWith::Item(item),
                }),
            ));
        }
    }
    for (evidence, source) in reads.evidence {
        if !evidence.is_empty() {
            found.push((origin, evidence, source.map(|s| DeclaredIn::written(db, s))));
        }
    }
    found
}

/// The unsafe code used by the evaluations made while typing `instance`'s
/// body and lowering the types it uses (`lowering_entries`). Running the
/// instance runs these evaluations' results, so entering it during evaluation
/// adds their evidence. Evaluating such a value can reach the instance again;
/// the cycle starts from nothing.
pub(crate) fn instance_lowering_evidence<'db>(
    db: &'db dyn HirAnalysisDb,
    instance: SemanticInstance<'db>,
) -> PackageEvidence<'db> {
    let evidence = instance_lowering_evidence_cached(db, instance);
    evidence.record_for_oracle(db);
    evidence
}

#[salsa::tracked(returns(copy), cycle_initial = instance_lowering_evidence_cycle_initial)]
fn instance_lowering_evidence_cached<'db>(
    db: &'db dyn HirAnalysisDb,
    instance: SemanticInstance<'db>,
) -> PackageEvidence<'db> {
    if graph_unsafe_ingots(db, db.dependency_graph()).is_empty() {
        return PackageEvidence::default();
    }
    let mut used = EvidenceBuilder::default();
    for (_, evidence, _) in lowering_entries(db, instance) {
        used.union(db, evidence);
    }
    used.finish(db)
}

fn instance_impl_reliance_cycle_initial<'db>(
    _db: &'db dyn HirAnalysisDb,
    _: salsa::Id,
    _instance: SemanticInstance<'db>,
) -> PackageEvidence<'db> {
    PackageEvidence::default()
}

fn instance_lowering_evidence_cycle_initial<'db>(
    _db: &'db dyn HirAnalysisDb,
    _: salsa::Id,
    _instance: SemanticInstance<'db>,
) -> PackageEvidence<'db> {
    PackageEvidence::default()
}

/// The unsafe code used to evaluate a constant written in a type, whatever the
/// evaluation ends in. A call in the constant stays a term of the type until
/// something needs its value, so a term is forced here: forcing is what runs
/// the code. A constant that waits on a parameter has run the closed calls
/// inside it (`N + u::peek()` runs `u::peek()` and stops at `N`), and a
/// failed one has run what it ran: all of it counts.
pub(super) fn written_const_evidence<'db>(
    db: &'db dyn HirAnalysisDb,
    written: &WrittenConst<'db>,
) -> PackageEvidence<'db> {
    let RecordedTerm::Constant(ty) = written.term else {
        return written.applied;
    };
    let &TyData::ConstTy(const_ty) = ty.data(db) else {
        return written.applied;
    };
    // A constant written as an array length or a generic argument has no type
    // of its own; its position gives it one.
    let ty = const_ty.ty(db);
    let expected = if ty.has_invalid(db) {
        written.expected
    } else {
        Some(ty)
    };
    let evaluated = const_ty.evaluate_with_evidence(db, expected);
    let mut used = EvidenceBuilder::default();
    used.union(db, written.applied);
    used.union(db, evaluated.evidence);
    // The largest parameter-free parts of what is written run too, whether or
    // not the compiler computed them while it simplified types.
    used.union(db, closed_parts_evidence(db, const_ty));
    used.union(db, closed_parts_evidence(db, evaluated.value));
    if matches!(
        evaluated.value.data(db),
        ConstTyData::Computation { .. } | ConstTyData::Abstract(..)
    ) {
        let forced = force_const_term_value(
            db,
            evaluated.value,
            CtfeConfig::default(),
            SemOrigin::Synthetic,
        );
        used.union(db, forced.evidence);
    }
    used.finish(db)
}

/// Where a package judges what it declares. The place that evaluates a
/// constant with all its inputs known owns its evidence: a declaration of the
/// checked package owns what its own check evaluates, and what a use
/// evaluates beyond that belongs to the use, in any package. An author is
/// reported for a package once (the report law), so a use leaves out the
/// authors that the declaration judged.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash, SalsaValue)]
pub(crate) struct DeclaredIn<'db> {
    pub(crate) ingot: Ingot<'db>,
    pub(crate) judged_with: JudgedWith<'db>,
}

/// Which declaration's check judges the evidence of a use.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash, SalsaValue)]
pub(crate) enum JudgedWith<'db> {
    /// No declaration of the checked package judges it.
    Never,
    /// The check of this item (`declaration_judged`).
    Item(ItemKind<'db>),
    Written(WrittenSource<'db>),
}

impl<'db> DeclaredIn<'db> {
    fn written(db: &'db dyn HirAnalysisDb, source: WrittenSource<'db>) -> Self {
        let item = match source {
            WrittenSource::Constant { item, .. } => item,
            WrittenSource::TypeDefault { owner, .. } => ItemKind::from(owner),
        };
        Self {
            ingot: item.top_mod(db).ingot(db),
            judged_with: JudgedWith::Written(source),
        }
    }
    /// Where the checked package that declares it wrote the constant, if it
    /// is a written constant.
    pub(super) fn written_span(self, db: &'db dyn HirAnalysisDb) -> Option<DynLazySpan<'db>> {
        match self.judged_with {
            JudgedWith::Written(WrittenSource::Constant {
                item,
                const_ty,
                entry: Some(entry),
                ..
            }) => written_const_span(db, item, entry, const_ty),
            _ => None,
        }
    }

    /// The evidence that the check of the package `root`, which declares this,
    /// has judged: `None` when the declaration is in another package or its
    /// own check does not judge it. What the check judged is what the own
    /// items of `root` judge (`declaration_judged`), by the one function.
    pub(super) fn judged_evidence(
        self,
        db: &'db dyn HirAnalysisDb,
        root: Ingot<'db>,
    ) -> Option<PackageEvidence<'db>> {
        if self.ingot != root {
            return None;
        }
        let item = match self.judged_with {
            JudgedWith::Never => return None,
            JudgedWith::Item(item) => item,
            JudgedWith::Written(source) => return source_judgment(db, source),
        };
        let mut judged = EvidenceBuilder::default();
        for (_, evidence) in declaration_judged(db, item) {
            judged.union(db, evidence);
        }
        Some(judged.finish(db))
    }
}

/// A named constant or omitted argument in a type default is judged even when
/// nothing takes the enclosing default. Read only the applications recorded
/// by its lowering. Direct anonymous bodies have their own declaration check.
fn nested_default_applications<'db>(
    db: &'db dyn HirAnalysisDb,
    owner: GenericParamOwner<'db>,
    index: usize,
) -> impl Iterator<Item = WrittenConst<'db>> {
    default_written_requirements(db, owner, index)
        .1
        .into_iter()
        .filter(|written| written.source.is_some())
}

// Only this parameter's own declaration can cover a local type default.
// Its body checks do not ask for the defining item's bounds again.
fn type_default_judgment<'db>(
    db: &'db dyn HirAnalysisDb,
    owner: GenericParamOwner<'db>,
    index: usize,
) -> PackageEvidence<'db> {
    let mut judged = EvidenceBuilder::default();
    for evaluation in generic_default_evaluations(db, owner, index) {
        judged.union(db, declaration_evaluation_evidence(db, evaluation));
    }
    let (goals, consts) = default_written_requirements(db, owner, index);
    for written in consts
        .into_iter()
        .filter(|written| written.source.is_some())
    {
        judged.union(db, written_const_evidence(db, &written));
    }
    // Judge only the projection the declaration can select before any
    // arguments are supplied. A caller may select more after substitution.
    let mut reads = Reads::default();
    for (goal, name) in goals {
        if let Some(name) = name {
            let item = ItemKind::from(owner);
            let solve_cx =
                TraitSolveCx::new(db, item.scope()).with_assumptions(param_env(db, item));
            read_projection(db, solve_cx, goal, name, &mut reads);
        }
    }
    for written in reads.consts {
        judged.union(db, written_const_evidence(db, &written));
    }
    for (evidence, _) in reads.evidence {
        judged.union(db, evidence);
    }
    judged.finish(db)
}

/// The check of a written occurrence, with its original parameters. An alias
/// can forward the same term with new arguments. Only the evidence that was
/// already present before substitution belongs to its declaration.
fn source_judgment<'db>(
    db: &'db dyn HirAnalysisDb,
    source: WrittenSource<'db>,
) -> Option<PackageEvidence<'db>> {
    match source {
        WrittenSource::TypeDefault { owner, index } => {
            Some(type_default_judgment(db, owner, index))
        }
        WrittenSource::Constant {
            item,
            const_ty,
            expected,
            entry: Some(_),
        } => declaration_judges_written_types(item).then(|| {
            let original = WrittenConst::from_record((
                RecordedTerm::Constant(const_ty),
                expected,
                None,
                PackageEvidence::default(),
            ));
            written_const_evidence(db, &original)
        }),
        // Parameter defaults have a declaration evaluation. Do not revisit
        // their item's bounds, which can refer back to the same trait.
        WrittenSource::Constant {
            item,
            const_ty,
            entry: None,
            ..
        } => {
            let TyData::ConstTy(ct) = const_ty.data(db) else {
                return None;
            };
            let ConstTyData::UnEvaluated { body, .. } = ct.data(db) else {
                return None;
            };
            declaration_const_evaluations(db, item)
                .into_iter()
                .find(|evaluation| evaluation.body == *body)
                .map(|evaluation| declaration_evaluation_evidence(db, evaluation))
        }
    }
}

fn subtract_local_source<'db>(
    db: &'db dyn HirAnalysisDb,
    item: ItemKind<'db>,
    source: Option<WrittenSource<'db>>,
    evidence: PackageEvidence<'db>,
) -> PackageEvidence<'db> {
    if evidence.is_empty() {
        return evidence;
    }
    let Some(source) = source else {
        return evidence;
    };
    // The declaration must still judge its own written term.
    if matches!(source, WrittenSource::Constant { item: owner, entry: Some(_), .. } if owner == item)
    {
        return evidence;
    }
    match DeclaredIn::written(db, source).judged_evidence(db, item.top_mod(db).ingot(db)) {
        Some(judged) => evidence.without_authors(db, judged),
        None => evidence,
    }
}

/// Everything that the check of the package's own `item` judges, each with the
/// place it is reported at: what the declaration's check evaluates
/// (constants, assertions, defaults, slots), what the types it writes
/// evaluate, the requirements of those types, the proofs the type of a `const`
/// uses and the `SolCompat` types of a `msg` variant. Each is the evidence of
/// the evaluations as far as they went, whatever they ended in. The one list:
/// the loop over the own items judges it and `DeclaredIn::judged_evidence`
/// unions it, so what a use leaves out is part of what was judged.
pub(super) fn declaration_judged<'db>(
    db: &'db dyn HirAnalysisDb,
    item: ItemKind<'db>,
) -> Vec<(SemanticDiagnosticSpan<'db>, PackageEvidence<'db>)> {
    let mut found = Vec::new();
    let slots: Vec<_> = match item {
        ItemKind::Contract(contract) => contract_slot_bodies(db, contract).collect(),
        _ => Vec::new(),
    };
    let predicates = where_predicate_bodies(db, item);
    let judges_types = declaration_judges_written_types(item);
    let mut written_consts = Vec::new();
    let mut header_const_args = EvidenceBuilder::default();
    if judges_types {
        for written in written_type_consts(db, item) {
            let evidence = subtract_local_source(
                db,
                item,
                written.source,
                written_const_evidence(db, &written),
            );
            let span = match written.argument {
                Some(body) => {
                    if written.judgment_site.is_none() {
                        header_const_args.union(db, evidence);
                    }
                    SemanticDiagnosticSpan::ConstArgument {
                        item,
                        site: written.judgment_site,
                        body,
                    }
                }
                None => written.judgment_site.map_or(
                    SemanticDiagnosticSpan::Item(item),
                    SemanticDiagnosticSpan::Written,
                ),
            };
            written_consts.push((span, evidence));
        }
    }
    let item_const_arg_evidence = header_const_args.finish(db);
    for evaluation in declaration_const_evaluations(db, item) {
        // A closed predicate is evaluated here and also judged as written
        // below. Both routes report the same author at the same predicate.
        let place = if slots.contains(&evaluation.body) || predicates.contains(&evaluation.body) {
            SemanticDiagnosticSpan::Written(evaluation.body.span().into())
        } else {
            SemanticDiagnosticSpan::Item(item)
        };
        let mut evidence = declaration_evaluation_evidence(db, evaluation);
        if matches!(place, SemanticDiagnosticSpan::Item(_)) && !item_const_arg_evidence.is_empty() {
            evidence = evidence.without_authors(db, item_const_arg_evidence);
        }
        if !evidence.is_empty() {
            found.push((place, evidence));
        }
    }
    // A condition of the `where` clause that depends on a parameter is checked
    // where the declaration is used, and what it writes is judged here.
    for body in predicates {
        found.push((
            SemanticDiagnosticSpan::Written(body.span().into()),
            written_body_closed_parts_evidence(db, body, TyId::bool(db)),
        ));
    }
    // A written bound is put to every implementation of its trait that fits
    // it. The package answers for what comparing them evaluates, at the bound.
    let origin_ingot = item.top_mod(db).ingot(db);
    if !graph_unsafe_ingots(db, db.dependency_graph()).is_empty() {
        if let Some(owner) = GenericParamOwner::from_item_opt(item) {
            for view in owner.params(db) {
                for written in nested_default_applications(db, owner, view.idx) {
                    let evidence = subtract_local_source(
                        db,
                        item,
                        written.source,
                        written_const_evidence(db, &written),
                    );
                    if !evidence.is_empty() {
                        let span = view.span().into_type_param().default_ty();
                        found.push((SemanticDiagnosticSpan::Written(span.into()), evidence));
                    }
                }
            }
        }
        let sites = written_trait_defaults(db, item, |span, (_, _, source, evidence)| {
            let evidence = subtract_local_source(db, item, source, evidence);
            if !evidence.is_empty() {
                found.push((SemanticDiagnosticSpan::Written(span), evidence));
            }
        });
        for site in sites {
            let mut used = EvidenceBuilder::default();
            for (source, evidence) in site.defaults {
                used.union(db, subtract_local_source(db, item, Some(source), evidence));
            }
            for goal in site.goals {
                used.union(
                    db,
                    candidate_charge(db, Pattern::Trait(goal), origin_ingot).evidence,
                );
            }
            if !site.projections.is_empty() {
                for &(goal, name) in &site.projections {
                    if default_owns_projection(db, origin_ingot, goal, Some(name)) {
                        continue;
                    }
                    used.union(
                        db,
                        candidate_charge(db, Pattern::Trait(goal), origin_ingot).evidence,
                    );
                }
                used.union(db, written_projection_evidence(db, item, &site.projections));
            }
            found.push((SemanticDiagnosticSpan::Written(site.span), used.finish(db)));
        }

        for (goal, span) in declaration_goals(db, item) {
            found.push((
                SemanticDiagnosticSpan::Written(span),
                candidate_charge(db, Pattern::Trait(goal), origin_ingot).evidence,
            ));
        }
    }
    // An implementation the package writes is checked against the
    // implementations of its trait that overlap it by shape.
    if let ItemKind::ImplTrait(implementation) = item
        && let Some(implementor) = lower_impl_trait_header(db, implementation)
    {
        found.push((
            SemanticDiagnosticSpan::Item(item),
            candidate_charge(db, Pattern::Overlap(implementor), origin_ingot).evidence,
        ));
    }
    if let ItemKind::ImplTrait(implementation) = item
        && !graph_unsafe_ingots(db, db.dependency_graph()).is_empty()
    {
        for (trait_hir, inherited_default, mut evidence) in
            implementation.assoc_const_evaluability_entries(db)
        {
            if let Some(default_body) = inherited_default
                && trait_hir.top_mod(db).ingot(db) == origin_ingot
                && let Some(evaluation) =
                    declaration_const_evaluations(db, ItemKind::Trait(trait_hir))
                        .into_iter()
                        .find(|evaluation| evaluation.body == default_body)
            {
                let judged = declaration_evaluation_evidence(db, evaluation);
                evidence = evidence.without_authors(db, judged);
            }
            if !item_const_arg_evidence.is_empty() {
                evidence = evidence.without_authors(db, item_const_arg_evidence);
            }
            if !evidence.is_empty() {
                found.push((SemanticDiagnosticSpan::Item(item), evidence));
            }
        }
    }
    // Each written type is judged where it is written.
    for (span, evidence) in declared_requirement_evidence(db, item, Members::All) {
        found.push((SemanticDiagnosticSpan::Written(span), evidence));
    }
    // The check of a `msg` variant evaluates the `SolCompat` types of its
    // fields.
    if let Some(evidence) = msg_variant_item_abi_evidence(db, item) {
        found.push((SemanticDiagnosticSpan::Item(item), evidence));
    }
    if judges_types || matches!(item, ItemKind::Func(_)) {
        // A written goal alone never reads an associated type. Follow
        // precisely the named members of projections, with a fresh visited
        // set per requesting site and the same selection as instance reads.
        if !graph_unsafe_ingots(db, db.dependency_graph()).is_empty() {
            for (span, projections) in written_projection_sites(db, item, !judges_types) {
                found.push((
                    SemanticDiagnosticSpan::Written(span),
                    written_projection_evidence(db, item, projections),
                ));
            }
        }
    }
    if judges_types {
        // The implementations that the type of a `const` selects, whether or
        // not its value is read.
        found.push((
            SemanticDiagnosticSpan::Item(item),
            written_proofs_evidence(db, item),
        ));
        found.extend(written_consts);
    }
    found
}

/// Whether the own items of the checked package judge what this item writes in
/// its types with the item: the constants (`written_type_consts`) and, for a
/// `const`, the proofs its type uses. The one list; the loop over the own
/// items and `DeclaredIn::judged_evidence` both ask it. The match names every
/// kind, so a new kind of item must be decided here.
pub(super) fn declaration_judges_written_types(item: ItemKind<'_>) -> bool {
    match item {
        ItemKind::Struct(_)
        | ItemKind::Enum(_)
        | ItemKind::TypeAlias(_)
        | ItemKind::Trait(_)
        | ItemKind::Impl(_)
        | ItemKind::ImplTrait(_)
        | ItemKind::Const(_) => true,
        // A function's types are judged with the function; a contract's
        // declarations through `declaration_const_evaluations`.
        ItemKind::TopMod(_)
        | ItemKind::Mod(_)
        | ItemKind::Func(_)
        | ItemKind::Contract(_)
        | ItemKind::StaticAssert(_)
        | ItemKind::Use(_)
        | ItemKind::Body(_) => false,
    }
}

/// The evidence of the proofs that the types a `const` item writes use: the
/// implementations they select. Judged with the item, whether or not its value
/// is read, as the item's check proves them.
pub(super) fn written_proofs_evidence<'db>(
    db: &'db dyn HirAnalysisDb,
    item: ItemKind<'db>,
) -> PackageEvidence<'db> {
    let ItemKind::Const(constant) = item else {
        return PackageEvidence::default();
    };
    let impl_ingots = graph_unsafe_impl_ingots(db, db.dependency_graph());
    if impl_ingots.is_empty() && graph_unsafe_ingots(db, db.dependency_graph()).is_empty() {
        return PackageEvidence::default();
    }
    let solve_cx = TraitSolveCx::new(db, item.scope());
    let mut proofs = Vec::new();
    prove_written_goals(db, solve_cx, item, Members::All, None, &[], &mut proofs);
    let user = BodyOwner::Const(constant);
    let mut relied = EvidenceBuilder::default();
    walk_proofs(db, proofs, &mut |implementation, _, args| {
        push_unsafe_impls(db, impl_ingots, user, implementation, &mut relied);
        relied.union(db, selection_evidence(db, implementation, args));
    });
    relied.finish(db)
}

/// The `unsafe impl`s that `instance` relies on, one for each package that
/// wrote any, in the order the walk meets them, whoever the checked root is.
/// An instance relies on an implementation that proves one of the
/// assumptions its body runs with:
/// - a bound of the function, of its implementation or of its trait, or
///   `Self: Trait` for a member of a trait (`instance_evidence`);
/// - a bound that an effect puts on its provider, including the effects a
///   row stands for (`forwarded_witnesses` of the instantiated effect
///   environment);
/// - a bound declared on a concrete struct or enum type used by the body;
/// - and, for each implementation these select, the proofs of its
///   conditions, of its trait's supertraits, and of the bounds its trait
///   puts on its associated types, as instantiated by the implementation.
///
/// The proofs form a graph that shares its parts, so each is read once. An
/// assumption of a generic caller proves nothing here: it is judged at the
/// call that supplies the implementation. The embedded libraries are trusted
/// for every root and are not recorded; which of the packages named is
/// trusted is the root's policy (`UnsafeTrust::judge_evidence`).
pub(crate) fn instance_impl_reliance<'db>(
    db: &'db dyn HirAnalysisDb,
    instance: SemanticInstance<'db>,
) -> PackageEvidence<'db> {
    let evidence = instance_impl_reliance_cached(db, instance);
    evidence.record_for_oracle(db);
    evidence
}

#[salsa::tracked(returns(copy), cycle_initial = instance_impl_reliance_cycle_initial)]
fn instance_impl_reliance_cached<'db>(
    db: &'db dyn HirAnalysisDb,
    instance: SemanticInstance<'db>,
) -> PackageEvidence<'db> {
    // With no `unsafe impl` outside the embedded libraries there is nothing to
    // find, and the proofs are not read: evaluation asks for this, and reading
    // them reads the written types of items, which evaluation may be lowering.
    let impl_ingots = graph_unsafe_impl_ingots(db, db.dependency_graph());
    if impl_ingots.is_empty() {
        return PackageEvidence::default();
    }
    let user = instance.key(db).owner(db);
    let mut relied = EvidenceBuilder::default();
    walk_selected_impls(db, instance, false, &[], |implementation, _, _| {
        push_unsafe_impls(db, impl_ingots, user, implementation, &mut relied);
    });
    relied.finish(db)
}

/// Records `implementation`, and the implementations that its obligations
/// select, when they are `unsafe impl`s of a package that wrote some.
fn push_unsafe_impls<'db>(
    db: &'db dyn HirAnalysisDb,
    impl_ingots: &FxHashSet<Ingot<'db>>,
    user: BodyOwner<'db>,
    implementation: ImplTrait<'db>,
    relied: &mut EvidenceBuilder<'db>,
) {
    let selected = std::iter::once(implementation).chain(
        impl_obligation_closure(db, implementation)
            .iter()
            .map(|&(implementation, _)| implementation),
    );
    for implementation in selected {
        let author = implementation.top_mod(db).ingot(db);
        if implementation.is_unsafe(db) && impl_ingots.contains(&author) {
            relied.push(Reliance {
                author,
                user,
                site: TrustSite::UnsafeImpl(implementation),
                via: None,
            });
        }
    }
}

/// The implementations that proving what `implementation` obliges its trait to
/// prove selects (`impl_declaration_obligations`), each with the arguments it
/// is selected with, and those that its own obligations select in turn. The
/// obligations are proved as the declaration's check proves them, once, with the
/// parameters of `implementation` abstract: an assumption proves nothing here,
/// and a use that supplies the parameters is judged by the conditions of its own
/// proof. The keys are implementations, so the closure is finite, and an
/// implementation that obliges itself is a cycle on one key.
#[salsa::tracked(returns(ref))]
fn direct_impl_obligations<'db>(
    db: &'db dyn HirAnalysisDb,
    implementation: ImplTrait<'db>,
) -> Vec<(ImplTrait<'db>, Vec<TyId<'db>>)> {
    let solve_cx = TraitSolveCx::new(db, implementation.scope())
        .with_assumptions(param_env(db, implementation.into()));
    let pending = impl_declaration_obligations(db, implementation)
        .into_iter()
        .filter(|(goal, _)| !collect_flags(db, *goal).contains(TyFlags::HAS_INVALID))
        .filter_map(|(goal, _)| prove(db, solve_cx, goal))
        .collect();
    let mut seen = FxHashSet::default();
    let mut direct = Vec::new();
    walk_proofs(db, pending, &mut |selected, _, args| {
        let entry = (selected, args.to_vec());
        if seen.insert(entry.clone()) {
            direct.push(entry);
        }
    });
    direct
}

#[salsa::tracked(returns(ref))]
fn impl_obligation_closure<'db>(
    db: &'db dyn HirAnalysisDb,
    implementation: ImplTrait<'db>,
) -> Vec<(ImplTrait<'db>, Vec<TyId<'db>>)> {
    let mut expanded = FxHashSet::default();
    expanded.insert(implementation);
    let mut pending = vec![implementation];
    let mut seen = FxHashSet::default();
    let mut found = Vec::new();
    while let Some(current) = pending.pop() {
        for (selected, args) in direct_impl_obligations(db, current) {
            let entry = (*selected, args.clone());
            if seen.insert(entry.clone()) {
                found.push(entry);
            }
            if expanded.insert(*selected) {
                pending.push(*selected);
            }
        }
    }
    // Which implementation a cycle is entered from decides the order they were
    // found in; the order that is kept is structural, so the one relied on
    // first for a package does not depend on the request order.
    found.sort_by_cached_key(|(selected, _)| implementation_position(db, *selected));
    found
}

#[salsa::tracked(returns(ref))]
fn ingot_impl_trait_positions<'db>(
    db: &'db dyn HirAnalysisDb,
    ingot: Ingot<'db>,
) -> FxHashMap<ImplTrait<'db>, (usize, usize)> {
    let mut positions = FxHashMap::default();
    for (module_idx, &top_mod) in ingot.all_modules(db).iter().enumerate() {
        for (item_idx, &item) in top_mod.all_items(db).iter().enumerate() {
            if let ItemKind::ImplTrait(implementation) = item {
                positions.insert(implementation, (module_idx, item_idx));
            }
        }
    }
    positions
}

/// Where `implementation` is written: its package, its module in the package
/// and its place among the module's items.
fn implementation_position<'db>(
    db: &'db dyn HirAnalysisDb,
    implementation: ImplTrait<'db>,
) -> (String, usize, usize) {
    let ingot = implementation.top_mod(db).ingot(db);
    let (module, item) = ingot_impl_trait_positions(db, ingot)
        .get(&implementation)
        .copied()
        .unwrap_or((usize::MAX, usize::MAX));
    (ingot.base(db).to_string(), module, item)
}

/// The `unsafe impl`s that selecting the constant `selected` relies on: those
/// that prove `goals` (the trait instance a trait constant is selected for, or
/// the bounds of the inherent impl a constant is selected from). The selection
/// is read where the type-level evaluator resolves the constant, whether or
/// not the machine goes on to run the selected body: a literal is folded, but
/// still needs its selection. The evidence names the selected constant's body
/// as its user.
pub(crate) fn const_selection_reliance<'db>(
    db: &'db dyn HirAnalysisDb,
    solve_cx: TraitSolveCx<'db>,
    goals: &[TraitInstId<'db>],
    selected: ConstTyId<'db>,
) -> PackageEvidence<'db> {
    let ConstTyData::UnEvaluated { body, ty, .. } = selected.data(db) else {
        // A selected constant that is already a value is one of the compiler's
        // own codec constants (`sol_codec_bits`), written in an embedded library.
        debug_assert!(
            matches!(
                selected.data(db),
                ConstTyData::Value(_) | ConstTyData::Description(_) | ConstTyData::Invalid(_)
            ),
            "a selected constant is unevaluated, a value or invalid"
        );
        return PackageEvidence::default();
    };
    // A selection made wholly inside the embedded libraries sees only their
    // implementations, and does not read the dependency graph.
    if common::stdlib::is_embedded_builtin(body.top_mod(db).ingot(db).base(db))
        && within_embedded_libraries(db, solve_cx.origin_ingot(), &goals)
        && within_embedded_libraries(db, solve_cx.origin_ingot(), &solve_cx.assumptions())
    {
        return PackageEvidence::default();
    }
    let impl_ingots = graph_unsafe_impl_ingots(db, db.dependency_graph());
    if impl_ingots.is_empty() && graph_unsafe_ingots(db, db.dependency_graph()).is_empty() {
        return PackageEvidence::default();
    }
    let user = BodyOwner::AnonConstBody {
        body: *body,
        expected: ty.unwrap_or_else(|| TyId::unit(db)),
    };
    let proofs = goals
        .iter()
        .filter_map(|&goal| prove(db, solve_cx, goal))
        .collect();
    let mut relied = EvidenceBuilder::default();
    walk_proofs(db, proofs, &mut |implementation, _, args| {
        push_unsafe_impls(db, impl_ingots, user, implementation, &mut relied);
        // Selecting it reads the constants its declarations write.
        relied.union(db, selection_evidence(db, implementation, args));
    });
    relied.finish(db)
}

type SuppliedBounds<'db> = (
    Ingot<'db>,
    Vec<(TraitInstId<'db>, TraitInstId<'db>)>,
    PredicateListId<'db>,
    &'db TypedBody<'db>,
);

/// Only the exact reliance already incurred at the supplying goal belongs
/// to the caller's body. A selected declaration can require additional work.
fn partition_supplied<'db>(
    db: &'db dyn HirAnalysisDb,
    evidence: PackageEvidence<'db>,
    supplied: PackageEvidence<'db>,
    forwarded: &mut EvidenceBuilder<'db>,
    local: &mut EvidenceBuilder<'db>,
) {
    let ev = evidence.incomplete_charge_reason(db);
    let sup = supplied.incomplete_charge_reason(db);
    if ev.candidate_limit {
        if sup.candidate_limit {
            forwarded.mark_incomplete_charge();
        } else {
            local.mark_incomplete_charge();
        }
    }
    if ev.recursive_type_limit {
        if sup.recursive_type_limit {
            forwarded.mark_incomplete_recursive_type();
        } else {
            local.mark_incomplete_recursive_type();
        }
    }
    for &entry in evidence.entries(db) {
        if supplied.entries(db).contains(&entry) {
            forwarded.push(entry);
        } else {
            local.push(entry);
        }
    }
}

/// The evaluations made by the constants written in the declarations of the
/// implementations that `instance`'s proofs select (`selection_evidence`):
/// selecting an implementation reads them. The walk reads this for the
/// instances it visits, and evaluation for the instances it enters
/// (`instance_selected_impl_evidence`), so a read through an implementation
/// has the same evidence on every route.
fn selected_impl_declaration_entries<'db>(
    db: &'db dyn HirAnalysisDb,
    instance: SemanticInstance<'db>,
    incoming: Option<DirectCall<'db>>,
    forwarded: &mut EvidenceBuilder<'db>,
) -> Vec<(
    SemOrigin<'db>,
    PackageEvidence<'db>,
    Option<DeclaredIn<'db>>,
)> {
    let watched = graph_unsafe_ingots(db, db.dependency_graph());
    if watched.is_empty() {
        return Vec::new();
    }
    let key = instance.key(db);
    let owner = key.owner(db);
    let origin = SemOrigin::Body(owner);
    let mut found = Vec::new();
    let supplied = incoming.and_then(|(caller, expr)| {
        let BodyOwner::Func(func, mode) = owner else {
            return None;
        };
        let callable = caller.typed_body(db).callable_expr(expr)?;
        if callable.callable_def() != CallableDef::Func(func) {
            return None;
        }
        let goals = callable.declared_bound_goals(db);
        (!goals.is_empty()).then(|| {
            (
                caller.owner(db).scope().ingot(db),
                goals,
                func_declared_bounds(db, func, mode),
                &infer_body(db, owner).1,
            )
        })
    });
    // A selected proof and the use of its assumption in the body can
    // both refer to this same comparison. Cache it per goal and scope.
    let mut cache = FxHashMap::default();
    let mut charge = |goal, ingot| {
        *cache
            .entry((goal, ingot))
            .or_insert_with(|| candidate_charge(db, Pattern::Trait(goal), ingot).evidence)
    };
    let supplied_goals = supplied
        .as_ref()
        .map_or(&[][..], |(_, goals, ..)| goals.as_slice());
    walk_selected_impls(
        db,
        instance,
        true,
        supplied_goals,
        |implementation, root, args| {
            let mut evidence = selection_evidence(db, implementation, args);
            if !evidence.is_empty()
                && let (Some(goal), Some((caller, ..))) = (root, &supplied)
            {
                let mut remaining = EvidenceBuilder::default();
                partition_supplied(
                    db,
                    evidence,
                    charge(goal, *caller),
                    forwarded,
                    &mut remaining,
                );
                evidence = remaining.finish(db);
            }
            if !evidence.is_empty() {
                found.push((origin, evidence, None));
            }
        },
    );
    found.extend(candidate_charge_entries(
        db,
        instance,
        supplied,
        forwarded,
        &mut charge,
    ));
    found
}

/// What the requirements that `instance` puts to the implementations of a trait
/// make the compiler evaluate (`candidate_charge`), each at the place that
/// makes the requirement:
/// - the body: the trait of each trait method it calls, the bounds each callee
///   declares as instantiated by the call, the bounds of the types it uses, the
///   bounds an effect puts on its provider, the requirements of its paths, and
///   whether the types it uses may be pinned;
/// - the written types of the items its code is written in, as the item judges
///   them (`DeclaredIn`), so the package that writes the item answers for them
///   where it is written and the walk leaves them out for it.
///
/// Whether a goal is proved by an assumption or by an implementation does not
/// matter: the requirement is made either way. The bounds the instance itself
/// is checked under are not charged here: the call that supplies them charges them.
fn candidate_charge_entries<'db>(
    db: &'db dyn HirAnalysisDb,
    instance: SemanticInstance<'db>,
    supplied: Option<SuppliedBounds<'db>>,
    forwarded: &mut EvidenceBuilder<'db>,
    charge: &mut impl FnMut(TraitInstId<'db>, Ingot<'db>) -> PackageEvidence<'db>,
) -> Vec<(
    SemOrigin<'db>,
    PackageEvidence<'db>,
    Option<DeclaredIn<'db>>,
)> {
    let key = instance.key(db);
    let owner = key.owner(db);
    let origin = SemOrigin::Body(owner);
    let ingot = owner.scope().ingot(db);
    let typed_body = key.typed_body(db);
    let mut found = Vec::new();
    let mut charged = FxHashSet::default();
    let mut body = EvidenceBuilder::default();
    let mut const_lookups = FxHashSet::default();
    for &lookup in typed_body.const_lookups() {
        if !const_lookups.insert(lookup) {
            continue;
        }
        match lookup.kind {
            ConstLookupKind::Inherent => {
                for (scope, candidates) in
                    inherent_const_candidates(db, lookup.receiver, lookup.name, lookup.origin)
                {
                    for candidate in candidates {
                        body.union(
                            db,
                            inherent_candidate_charge(db, candidate, lookup.receiver, scope),
                        );
                    }
                }
            }
            ConstLookupKind::Trait => {
                body.union(
                    db,
                    candidate_charge(
                        db,
                        Pattern::SelfTy {
                            ty: lookup.receiver,
                            trait_: None,
                            member: Some(MemberName::Const(lookup.name)),
                        },
                        lookup.origin,
                    )
                    .evidence,
                );
            }
            ConstLookupKind::TraitPattern(_) => {}
        }
    }
    let mut goals = Vec::new();
    for (expr, callable) in typed_body.callable_exprs() {
        // Binding the instance replaces the assumption's proof. Its template
        // still identifies the declared bound used at this expression.
        let assumed = supplied
            .as_ref()
            .and_then(|(_, supplied, declared, template)| {
                let goal = callable.trait_inst?;
                if !supplied.iter().any(|&(_, supplied)| supplied == goal) {
                    return None;
                }
                let callable = template.callable_expr(expr)?;
                let Evidence::Assumption(index) = callable.evidence()?.data(db) else {
                    return None;
                };
                let &bound = template.signature().list(db).get(*index as usize)?;
                (callable.trait_inst == Some(bound) && declared.list(db).contains(&bound))
                    .then_some((callable, bound))
            });
        if let Some(goal) = callable.trait_inst {
            goals.push((goal, assumed.is_some()));
        }
        let receiver_bounds = assumed.map(|(template, bound)| {
            template
                .declared_bound_goals(db)
                .into_iter()
                .filter_map(|(source, goal)| (goal == bound).then_some(source))
                .collect::<Vec<_>>()
        });
        for (source, goal) in callable.declared_bound_goals(db) {
            // A trait callable can also list its receiver requirement as a
            // bound. A distinct bound can become the same goal on specialization.
            let repeats = callable.trait_inst == Some(goal)
                && receiver_bounds
                    .as_ref()
                    .is_some_and(|bounds| bounds.contains(&source));
            goals.push((goal, repeats));
        }
    }
    goals.extend(
        typed_body
            .path_trust_goals()
            .iter()
            .map(|&(goal, _)| (goal, false)),
    );
    // These goals need candidate charges. The selected unsafe impl evidence
    // is recorded by evaluation at the constant expression or pattern.
    let trait_const_goals = typed_body
        .const_refs()
        .filter_map(|reference| match reference {
            ConstRef::TraitConst { use_, .. } => Some(use_.inst()),
            _ => None,
        });
    let pattern_goals = typed_body
        .const_lookups()
        .iter()
        .filter_map(|lookup| match lookup.kind {
            ConstLookupKind::TraitPattern(goal) => Some(goal),
            _ => None,
        });
    goals.extend(
        trait_const_goals
            .chain(pattern_goals)
            .map(|goal| (goal, false)),
    );
    if let Some(env) = instantiated_effect_env(db, instance) {
        goals.extend(
            env.forwarded_witnesses(db)
                .iter()
                .map(|&goal| (goal, false)),
        );
    }
    let mut seen_adts = FxHashSet::default();
    let mut adts = Vec::new();
    if collect_concrete_adts(db, typed_body, true, &mut seen_adts, &mut adts) {
        body.mark_incomplete_recursive_type();
    }
    for (adt, ty) in &adts {
        let args = ty.generic_args(db);
        if !args.is_empty() {
            goals.extend(
                collect_constraints(db, adt.as_generic_param_owner(db))
                    .instantiate(db, args)
                    .list(db)
                    .iter()
                    .map(|&goal| (goal, false)),
            );
        }
        body.union(db, pin_charge(db, *ty, ingot).evidence);
    }
    let (param_owner, items) = written_sources(db, owner);
    let args = key.subst(db).generic_args(db);
    let subst = param_owner
        .filter(|_| !args.is_empty())
        .and_then(|owner| CompleteSubst::for_owner(db, owner, args.to_vec()).ok());
    let written: Vec<_> = items
        .into_iter()
        .map(|item| {
            let goals = written_type_trust_goals(db, item, declared_members(db, owner, item))
                .into_iter()
                .filter_map(|goal| match &subst {
                    Some(subst) => substitute_complete(db, goal, subst).ok(),
                    None => Some(goal),
                })
                .collect::<Vec<_>>();
            (item, goals)
        })
        .collect();
    for &(goal, uses_bound) in &goals {
        if !charged.insert(goal) {
            continue;
        }
        let evidence = charge(goal, ingot);
        if let Some((caller, ..)) = &supplied
            && uses_bound
            && !evidence.is_empty()
            && !goals
                .iter()
                .any(|&(other, uses_bound)| other == goal && !uses_bound)
            && !written.iter().any(|(_, goals)| goals.contains(&goal))
        {
            // Scope can differ for the same goal. Evidence that appears only
            // when the callee compares it remains at the reached call.
            partition_supplied(db, evidence, charge(goal, *caller), forwarded, &mut body);
        } else {
            body.union(db, evidence);
        }
    }
    let mut lookups = FxHashSet::default();
    for &lookup in typed_body.method_lookups() {
        if lookups.insert(lookup) {
            lookup.charge(db, ingot, &mut body);
        }
    }
    let body = body.finish(db);
    if !body.is_empty() {
        found.push((origin, body, None));
    }
    for (item, goals) in written {
        let mut used = EvidenceBuilder::default();
        for goal in goals {
            if charged.insert(goal) {
                used.union(
                    db,
                    candidate_charge(db, Pattern::Trait(goal), ingot).evidence,
                );
            }
        }
        let evidence = used.finish(db);
        if !evidence.is_empty() {
            found.push((
                origin,
                evidence,
                Some(DeclaredIn {
                    ingot: item.top_mod(db).ingot(db),
                    judged_with: JudgedWith::Item(item),
                }),
            ));
        }
    }
    found
}

/// The unsafe code used by the declarations of the implementations that the
/// proofs of `instance` select, for an evaluation that enters it. Evaluating
/// them can reach the instance again; the cycle starts from nothing.
pub(crate) fn instance_selected_impl_evidence<'db>(
    db: &'db dyn HirAnalysisDb,
    instance: SemanticInstance<'db>,
) -> PackageEvidence<'db> {
    let evidence = instance_selected_impl_evidence_cached(db, instance);
    evidence.record_for_oracle(db);
    evidence
}

#[salsa::tracked(returns(copy), cycle_initial = instance_lowering_evidence_cycle_initial)]
fn instance_selected_impl_evidence_cached<'db>(
    db: &'db dyn HirAnalysisDb,
    instance: SemanticInstance<'db>,
) -> PackageEvidence<'db> {
    let mut used = EvidenceBuilder::default();
    for (_, evidence, _) in
        selected_impl_declaration_entries(db, instance, None, &mut EvidenceBuilder::default())
    {
        used.union(db, evidence);
    }
    used.finish(db)
}

/// What selecting `implementation` with `args` reads in declarations: its
/// header, and what the implementations that it obliges its trait to prove
/// select read in the same way. The implementations are finite, so the set is
/// (`impl_obligation_closure`).
fn selection_evidence<'db>(
    db: &'db dyn HirAnalysisDb,
    implementation: ImplTrait<'db>,
    args: &[TyId<'db>],
) -> PackageEvidence<'db> {
    let mut used = EvidenceBuilder::default();
    used.union(db, selection_declaration_evidence(db, implementation, args));
    for (selected, selected_args) in impl_obligation_closure(db, implementation) {
        used.union(
            db,
            selection_declaration_evidence(db, *selected, selected_args),
        );
    }
    used.finish(db)
}

/// What selecting `implementation` for the arguments `args` reads: the
/// constants of its header, with the arguments it was selected with (the
/// solver evaluated exactly these when it selected it, so they are cached),
/// and `impl_bound_evidence`.
fn selection_declaration_evidence<'db>(
    db: &'db dyn HirAnalysisDb,
    implementation: ImplTrait<'db>,
    args: &[TyId<'db>],
) -> PackageEvidence<'db> {
    let mut used = EvidenceBuilder::default();
    for written in instantiate_written(
        db,
        written_consts_in(db, ItemKind::ImplTrait(implementation), Members::Header),
        Some(GenericParamOwner::ImplTrait(implementation)),
        args,
    ) {
        used.union(db, written_const_evidence(db, &written));
    }
    used.union(db, impl_bound_evidence(db, implementation));
    used.finish(db)
}

/// What the declaration of `implementation` makes selecting it read, as the
/// declaration's own check evaluated it: the constants of its trait's header
/// and of the bounds on its associated types, instantiated with the
/// implementation's declared trait reference (its parameters abstract), and
/// what the requirements of its header and of its trait's header and bounds
/// evaluate. Keyed by the implementation, so it creates no keys of its own; an
/// evaluation that reaches it again is a cycle that starts from nothing.
fn impl_bound_evidence<'db>(
    db: &'db dyn HirAnalysisDb,
    implementation: ImplTrait<'db>,
) -> PackageEvidence<'db> {
    let evidence = impl_bound_evidence_cached(db, implementation);
    evidence.record_for_oracle(db);
    evidence
}

#[salsa::tracked(returns(copy), cycle_initial = impl_bound_evidence_cycle_initial)]
fn impl_bound_evidence_cached<'db>(
    db: &'db dyn HirAnalysisDb,
    implementation: ImplTrait<'db>,
) -> PackageEvidence<'db> {
    let Ok(declared) = implementation.trait_inst_result(db) else {
        return PackageEvidence::default();
    };
    let hir_trait = declared.def(db);
    let mut used = EvidenceBuilder::default();
    for written in instantiate_written(
        db,
        written_consts_in(db, ItemKind::Trait(hir_trait), Members::HeaderAndBounds),
        Some(GenericParamOwner::Trait(hir_trait)),
        declared.args(db),
    ) {
        used.union(db, written_const_evidence(db, &written));
    }
    for (item, members) in [
        (ItemKind::ImplTrait(implementation), Members::Header),
        (ItemKind::Trait(hir_trait), Members::HeaderAndBounds),
    ] {
        for (_, evidence) in declared_requirement_evidence(db, item, members) {
            used.union(db, evidence);
        }
    }
    used.finish(db)
}

fn impl_bound_evidence_cycle_initial<'db>(
    _db: &'db dyn HirAnalysisDb,
    _: salsa::Id,
    _implementation: ImplTrait<'db>,
) -> PackageEvidence<'db> {
    PackageEvidence::default()
}

/// Visits each implementation that the proofs behind `instance` select, with
/// its trait, in the order the walk meets them (see `instance_impl_reliance`
/// for which proofs these are).
fn walk_selected_impls<'db>(
    db: &'db dyn HirAnalysisDb,
    instance: SemanticInstance<'db>,
    with_const_reads: bool,
    supplied: &[(TraitInstId<'db>, TraitInstId<'db>)],
    mut visit: impl FnMut(ImplTrait<'db>, Option<TraitInstId<'db>>, &[TyId<'db>]),
) {
    let key = instance.key(db);
    let solve_cx = TraitSolveCx::new(db, key.impl_env(db).normalization_scope(db));
    let typed_body = key.typed_body(db);
    let goals = typed_body.signature();
    let proofs = instance_evidence(db, goals, key.evidence(db), solve_cx, key.owner(db));
    let mut pending = Vec::new();
    // Preserve the root through the proof's conditions. Other roots can
    // independently reach the same declaration and still own its evidence.
    for (&goal, &proof) in goals.list(db).iter().zip(proofs.entries(db)) {
        let Some(proof) = proof else { continue };
        if supplied.iter().any(|&(_, bound)| bound == goal) {
            walk_proofs(db, vec![proof], &mut |implementation, _, args| {
                visit(implementation, Some(goal), args);
            });
        } else {
            pending.push(proof);
        }
    }
    if let Some(env) = instantiated_effect_env(db, instance) {
        pending.extend(
            env.forwarded_witnesses(db)
                .iter()
                .filter_map(|&witness| prove(db, solve_cx, witness)),
        );
    }
    pending.extend(concrete_adt_bound_proofs(db, solve_cx, typed_body));
    pending.extend(path_and_written_trust_proofs(db, solve_cx, key, typed_body));
    // Reading a trait's constant selects an implementation: the checker's proof
    // of the use's trait goal. The declarations of the implementations read
    // that way are read here; the `unsafe impl`s behind such a read are found
    // where the constant is evaluated (`eval_const_ref`), so they are not
    // listed again for the instance.
    if with_const_reads {
        pending.extend(
            typed_body
                .const_refs()
                .filter_map(|const_ref| match const_ref {
                    ConstRef::TraitConst { evidence, .. } => evidence,
                    ConstRef::Const(_) | ConstRef::InherentConst(_) => None,
                }),
        );
    }
    walk_proofs(db, pending, &mut |implementation, _, args| {
        visit(implementation, None, args)
    });
}

/// Visits each implementation that the closure of `pending` selects: the
/// proofs and those of the conditions of each selected implementation, each
/// read once. What an implementation obliges its trait to prove (its
/// supertraits and the bounds on its associated types) is read once for each
/// implementation (`impl_obligation_closure`), not at each instantiation.
fn walk_proofs<'db>(
    db: &'db dyn HirAnalysisDb,
    mut pending: Vec<EvidenceId<'db>>,
    visit: &mut impl FnMut(ImplTrait<'db>, TraitInstId<'db>, &[TyId<'db>]),
) {
    // Depth first, in the order the proofs are listed.
    pending.reverse();
    let mut visited = FxHashSet::default();
    while let Some(proof) = pending.pop() {
        if !visited.insert(proof) {
            continue;
        }
        let Evidence::Impl {
            selected,
            instantiated,
            conds,
        } = proof.data(db)
        else {
            continue;
        };
        let trait_inst = instantiated.trait_(db);
        if let ImplementorOrigin::Hir(implementation) = selected.origin(db) {
            visit(implementation, trait_inst, instantiated.params(db));
        }
        pending.extend(conds.iter().rev());
    }
}

/// The proofs of trait bounds declared on concrete struct and enum types that
/// `typed_body` uses (directly or through fields of those types), plus any
/// type-alias bounds and written associated-type projections written in those
/// concrete struct and enum declarations.
fn concrete_adt_bound_proofs<'db>(
    db: &'db dyn HirAnalysisDb,
    solve_cx: TraitSolveCx<'db>,
    typed_body: &TypedBody<'db>,
) -> Vec<EvidenceId<'db>> {
    let mut seen = FxHashSet::default();
    let mut adts = Vec::new();
    let _ = collect_concrete_adts(db, typed_body, false, &mut seen, &mut adts);
    let mut proofs = Vec::new();
    for (adt, ty) in adts {
        let args = ty.generic_args(db);
        let owner = adt.as_generic_param_owner(db);
        if !args.is_empty() {
            let bounds = collect_constraints(db, owner).instantiate(db, args);
            for &goal in bounds.list(db) {
                proofs.extend(prove(db, solve_cx, goal));
            }
        }
        let item = match adt.adt_ref(db) {
            AdtRef::Struct(s) => ItemKind::Struct(s),
            AdtRef::Enum(e) => ItemKind::Enum(e),
        };
        prove_written_goals(
            db,
            solve_cx,
            item,
            Members::All,
            Some(owner),
            args,
            &mut proofs,
        );
    }
    proofs
}

/// The proofs of type-alias bounds and written associated-type projections
/// appearing in `typed_body`'s resolved paths and in the written types of
/// `key`'s body and declaring item.
fn path_and_written_trust_proofs<'db>(
    db: &'db dyn HirAnalysisDb,
    solve_cx: TraitSolveCx<'db>,
    key: SemanticInstanceKey<'db>,
    typed_body: &TypedBody<'db>,
) -> Vec<EvidenceId<'db>> {
    let mut proofs = Vec::new();
    for &(goal, _) in typed_body.path_trust_goals() {
        if !collect_flags(db, goal).contains(TyFlags::HAS_INVALID) {
            proofs.extend(prove(db, solve_cx, goal));
        }
    }
    let args = key.subst(db).generic_args(db);
    let (param_owner, items) = written_sources(db, key.owner(db));
    for item in items {
        let members = declared_members(db, key.owner(db), item);
        prove_written_goals(db, solve_cx, item, members, param_owner, args, &mut proofs);
    }
    proofs
}

/// The items whose written types `owner`'s code uses, with the generic
/// parameters that the instance's arguments supply: its body, then the item
/// that declares it.
fn written_sources<'db>(
    db: &'db dyn HirAnalysisDb,
    owner: BodyOwner<'db>,
) -> (Option<GenericParamOwner<'db>>, Vec<ItemKind<'db>>) {
    let param_owner = match owner {
        BodyOwner::Func(func, _) => Some(GenericParamOwner::Func(func)),
        BodyOwner::AnonConstBody { body, .. } => body
            .scope()
            .parent_item(db)
            .and_then(GenericParamOwner::from_item_opt),
        BodyOwner::Closure { def, .. } => def
            .body
            .scope()
            .parent_item(db)
            .and_then(GenericParamOwner::from_item_opt),
        BodyOwner::Const(_)
        | BodyOwner::ContractInit { .. }
        | BodyOwner::ContractRecvArm { .. } => None,
    };
    let mut items = Vec::new();
    if let Some(body) = owner.body(db) {
        items.push(ItemKind::Body(body));
    }
    match owner {
        BodyOwner::Func(func, _) => items.push(ItemKind::Func(func)),
        BodyOwner::Const(c) => items.push(ItemKind::Const(c)),
        BodyOwner::ContractInit { contract } | BodyOwner::ContractRecvArm { contract, .. } => {
            items.push(ItemKind::Contract(contract))
        }
        BodyOwner::AnonConstBody { .. } | BodyOwner::Closure { .. } => {}
    }
    // The impl or trait that declares a method or an associated constant
    // value writes types of its own (its header, its associated types).
    let declaring = match owner {
        BodyOwner::Func(func, _) => func.scope().parent_item(db),
        // A header constant is already being checked with the caller's
        // bindings. Reopening the declaration here would check its entire
        // header again with identity arguments, including sibling predicates.
        BodyOwner::AnonConstBody { body, .. } => body.scope().parent_item(db).filter(|item| {
            // A default is judged with its trait. Retain the constant body
            // itself above without charging the enclosing header again.
            if let Some(owner @ GenericParamOwner::Trait(_)) = param_owner
                && crate::analysis::ty::generic_defaults::default_param_of_body(db, owner, body)
                    .is_some()
            {
                return false;
            }
            !matches!(GenericParamOwner::from_item_opt(*item),
                Some(owner @ (GenericParamOwner::ImplTrait(_) | GenericParamOwner::Impl(_)))
                    if is_candidate_header_body(db, owner, body))
        }),
        _ => None,
    };
    items.extend(declaring.filter(|item| {
        matches!(
            item,
            ItemKind::Impl(_) | ItemKind::ImplTrait(_) | ItemKind::Trait(_)
        )
    }));
    (param_owner, items)
}

/// The constants written in the types that `instance`'s code uses, as
/// instantiated for it: in its body's paths, its body and declaration, and
/// the concrete structs and enums it uses.
fn written_consts_of<'db>(
    db: &'db dyn HirAnalysisDb,
    key: SemanticInstanceKey<'db>,
    typed_body: &TypedBody<'db>,
) -> (Vec<WrittenConst<'db>>, bool) {
    let mut found = typed_body.path_consts().to_vec();
    let args = key.subst(db).generic_args(db);
    let (param_owner, items) = written_sources(db, key.owner(db));
    for item in items {
        let written = written_consts_in(db, item, declared_members(db, key.owner(db), item));
        found.extend(instantiate_written(db, written, param_owner, args));
    }
    let mut seen = FxHashSet::default();
    let mut adts = Vec::new();
    let truncated = collect_concrete_adts(db, typed_body, true, &mut seen, &mut adts);
    for (adt, ty) in adts {
        let item = match adt.adt_ref(db) {
            AdtRef::Struct(s) => ItemKind::Struct(s),
            AdtRef::Enum(e) => ItemKind::Enum(e),
        };
        found.extend(instantiate_written(
            db,
            written_type_consts(db, item),
            Some(adt.as_generic_param_owner(db)),
            ty.generic_args(db),
        ));
    }
    (found, truncated)
}

/// Which of the written types of `item`, the impl or trait that declares
/// `owner`'s code, the code reads: the header, and the declared type of the
/// associated constant it computes. What the other members write is read where
/// they are used. Any other item is read whole.
fn declared_members<'db>(
    db: &'db dyn HirAnalysisDb,
    owner: BodyOwner<'db>,
    item: ItemKind<'db>,
) -> Members {
    let body = match owner {
        BodyOwner::AnonConstBody { body, .. } => Some(body),
        _ => None,
    };
    let idx = match item {
        ItemKind::ImplTrait(impl_trait) => impl_trait
            .hir_consts(db)
            .iter()
            .position(|c| body.is_some() && c.value.to_opt() == body),
        ItemKind::Impl(impl_) => impl_
            .hir_consts(db)
            .iter()
            .position(|c| body.is_some() && c.value.to_opt() == body),
        ItemKind::Trait(trait_) => trait_
            .assoc_consts(db)
            .position(|c| body.is_some() && c.default_body(db) == body),
        _ => return Members::All,
    };
    match idx {
        Some(idx) => Members::HeaderAnd(ItemMember::AssocConst(idx as u16)),
        None => Members::Header,
    }
}

/// What reading associated types found: the constants they write, and the
/// unsafe code that discharging the requirements of the types they write used.
#[derive(Default)]
struct Reads<'db> {
    consts: Vec<WrittenConst<'db>>,
    evidence: Vec<(PackageEvidence<'db>, Option<WrittenSource<'db>>)>,
    /// Equality comparisons read the named type but do not check its
    /// declaration again. Follow its projections on the candidate budget.
    deferred: Option<Vec<(TraitInstId<'db>, ProjectionName<'db>)>>,
    /// The projections read, each once.
    visited: FxHashSet<(TraitInstId<'db>, ProjectionName<'db>)>,
}

/// Reading an admitted candidate for an associated-type equality uses the
/// same definition or default as an explicit projection. Re-entering the
/// member's own obligation checks here would restart the candidate walk.
pub(crate) fn candidate_binding_evidence<'db>(
    db: &'db dyn HirAnalysisDb,
    implementation: ImplTrait<'db>,
    trait_inst: TraitInstId<'db>,
    name: IdentId<'db>,
    args: &[TyId<'db>],
    step: impl FnMut(TraitInstId<'db>) -> bool,
) -> PackageEvidence<'db> {
    let solve_cx = TraitSolveCx::new(db, implementation.scope());
    let mut found = Reads {
        deferred: Some(Vec::new()),
        ..Reads::default()
    };
    read_assoc_ty(
        db,
        solve_cx,
        implementation,
        Some(trait_inst),
        name.into(),
        args,
        &mut found,
    );
    finish_candidate_reads(db, solve_cx, found, step)
}

pub(crate) fn candidate_projection_evidence<'db>(
    db: &'db dyn HirAnalysisDb,
    owner: GenericParamOwner<'db>,
    projections: Vec<(TraitInstId<'db>, ProjectionName<'db>)>,
    step: impl FnMut(TraitInstId<'db>) -> bool,
) -> PackageEvidence<'db> {
    let found = Reads {
        deferred: Some(projections),
        ..Reads::default()
    };
    finish_candidate_reads(db, TraitSolveCx::new(db, owner.scope()), found, step)
}

fn finish_candidate_reads<'db>(
    db: &'db dyn HirAnalysisDb,
    solve_cx: TraitSolveCx<'db>,
    mut found: Reads<'db>,
    mut step: impl FnMut(TraitInstId<'db>) -> bool,
) -> PackageEvidence<'db> {
    while let Some((goal, name)) = found.deferred.as_mut().and_then(Vec::pop) {
        if !step(goal) {
            break;
        }
        read_projection(db, solve_cx, goal, name, &mut found);
    }
    let mut used = EvidenceBuilder::default();
    for written in found.consts {
        used.union(db, written_const_evidence(db, &written));
    }
    used.finish(db)
}

/// The constants written in the associated types that `instance`'s code
/// projects: for each written projection `<T as Tr>::A` of its body and of the
/// items it is written in, what the implementation that answers it writes as
/// `A` (or the trait's default for `A`), with that implementation's arguments,
/// and what the projections in those types read in turn. The projection is
/// what reads the type; the implementation's other members are not read. For
/// the arm of a contract's `recv`, the projection is
/// `<variant as MsgVariant>::Return`, which the check of the arm reads.
fn projected_assoc_ty_reads<'db>(
    db: &'db dyn HirAnalysisDb,
    key: SemanticInstanceKey<'db>,
    typed_body: &TypedBody<'db>,
) -> Reads<'db> {
    let solve_cx = TraitSolveCx::new(db, key.impl_env(db).normalization_scope(db));
    let mut found = Reads::default();
    for &(goal, name) in typed_body.path_trust_goals() {
        if let Some(name) = name {
            read_projection(db, solve_cx, goal, name, &mut found);
        }
    }
    let args = key.subst(db).generic_args(db);
    let (param_owner, items) = written_sources(db, key.owner(db));
    for item in items {
        let projected = written_type_projected(db, item, declared_members(db, key.owner(db), item));
        for (goal, name) in substitute_projected(db, projected, param_owner, args) {
            read_projection(db, solve_cx, goal, name, &mut found);
        }
    }
    // The arm of a `recv` receives a variant, and its check reads the variant's
    // `Return`. The implementation is looked for in the variant's own package
    // as well as the contract's (`msg_variant_hir_impl`).
    if let BodyOwner::ContractRecvArm {
        contract,
        recv_idx,
        arm_idx,
    } = key.owner(db)
        && let Some(variant) = recv_arm_resolution(db, contract, recv_idx, arm_idx).variant
        && let Some(implementation) = msg_variant_hir_impl(db, variant.ty, contract.scope())
    {
        read_assoc_ty(
            db,
            solve_cx,
            implementation,
            None,
            IdentId::new(db, "Return".to_string()).into(),
            &[],
            &mut found,
        );
    }
    found
}

/// `projected` with the generic parameters of `param_owner` replaced by `args`.
fn substitute_projected<'db>(
    db: &'db dyn HirAnalysisDb,
    projected: Vec<(TraitInstId<'db>, ProjectionName<'db>)>,
    param_owner: Option<GenericParamOwner<'db>>,
    args: &[TyId<'db>],
) -> Vec<(TraitInstId<'db>, ProjectionName<'db>)> {
    let subst = param_owner
        .filter(|_| !args.is_empty())
        .and_then(|owner| CompleteSubst::for_owner(db, owner, args.to_vec()).ok());
    projected
        .into_iter()
        .filter_map(|(goal, name)| match &subst {
            Some(subst) => Some((substitute_complete(db, goal, subst).ok()?, name)),
            None => Some((goal, name)),
        })
        .collect()
}

fn written_projection_evidence<'db>(
    db: &'db dyn HirAnalysisDb,
    item: ItemKind<'db>,
    projections: &[(TraitInstId<'db>, ProjectionName<'db>)],
) -> PackageEvidence<'db> {
    let solve_cx = TraitSolveCx::new(db, item.scope()).with_assumptions(param_env(db, item));
    let mut reads = Reads::default();
    for &(goal, name) in projections {
        read_projection(db, solve_cx, goal, name, &mut reads);
    }
    let mut used = EvidenceBuilder::default();
    for (evidence, source) in reads.evidence {
        used.union(db, subtract_local_source(db, item, source, evidence));
    }
    for written in reads.consts {
        used.union(
            db,
            subtract_local_source(
                db,
                item,
                written.source,
                written_const_evidence(db, &written),
            ),
        );
    }
    used.finish(db)
}

/// Reads what the implementation that answers `goal` writes as the
/// associated type `name`, once for each projection.
fn read_projection<'db>(
    db: &'db dyn HirAnalysisDb,
    solve_cx: TraitSolveCx<'db>,
    goal: TraitInstId<'db>,
    name: ProjectionName<'db>,
    found: &mut Reads<'db>,
) {
    if collect_flags(db, goal).contains(TyFlags::HAS_INVALID) || !found.visited.insert((goal, name))
    {
        return;
    }
    let Selection::Unique(resolved) = resolve_trait_impl_instance(db, solve_cx, goal) else {
        return;
    };
    if let ImplementorOrigin::Hir(implementation) = resolved.selected().origin(db) {
        read_assoc_ty(
            db,
            solve_cx,
            implementation,
            Some(resolved.trait_inst()),
            name,
            resolved.impl_args(db),
            found,
        );
    }
}

/// Reads the associated type `name` of `implementation`, instantiated with
/// `impl_args`: its definition, or the default of the trait `trait_inst` when
/// the implementation omits it, and the projections written in it.
fn read_assoc_ty<'db>(
    db: &'db dyn HirAnalysisDb,
    solve_cx: TraitSolveCx<'db>,
    implementation: ImplTrait<'db>,
    trait_inst: Option<TraitInstId<'db>>,
    name: ProjectionName<'db>,
    impl_args: &[TyId<'db>],
    found: &mut Reads<'db>,
) {
    let source = name
        .source
        .map(|(owner, index)| WrittenSource::TypeDefault { owner, index });
    let (item, owner, args, member) = match implementation
        .types(db)
        .iter()
        .position(|assoc| assoc.name.to_opt() == Some(name.name))
    {
        Some(idx) => (
            ItemKind::ImplTrait(implementation),
            GenericParamOwner::ImplTrait(implementation),
            impl_args,
            ItemMember::AssocTypeDef(idx as u16),
        ),
        None => {
            let Some(trait_inst) = trait_inst else {
                return;
            };
            let hir_trait = trait_inst.def(db);
            let Some(idx) = hir_trait
                .assoc_types(db)
                .position(|assoc| assoc.name(db) == Some(name.name))
            else {
                return;
            };
            (
                ItemKind::Trait(hir_trait),
                GenericParamOwner::Trait(hir_trait),
                trait_inst.args(db).as_slice(),
                ItemMember::AssocTypeDefault(idx as u16),
            )
        }
    };
    found.consts.extend(
        instantiate_written(
            db,
            written_consts_in(db, item, Members::Only(member)),
            Some(owner),
            args,
        )
        .into_iter()
        .map(|mut written| {
            written.source = source.or(written.source);
            written
        }),
    );
    if let Some(deferred) = &mut found.deferred {
        let projections = written_type_projected(db, item, Members::Only(member));
        deferred.extend(substitute_projected(db, projections, Some(owner), args));
        return;
    }
    let subst = CompleteSubst::for_owner(db, owner, args.to_vec()).ok();
    for (evidence, nested) in member_requirements(db, item, member, solve_cx.origin_ingot(), subst)
    {
        found.evidence.push((evidence, source));
        for &(goal, mut nested_name) in nested {
            nested_name.source = name.source.or(nested_name.source);
            read_projection(db, solve_cx, goal, nested_name, found);
        }
    }
}

/// `written` with the generic parameters of `param_owner` replaced by `args`.
fn instantiate_written<'db>(
    db: &'db dyn HirAnalysisDb,
    written: Vec<WrittenConst<'db>>,
    param_owner: Option<GenericParamOwner<'db>>,
    args: &[TyId<'db>],
) -> Vec<WrittenConst<'db>> {
    let subst = param_owner
        .filter(|_| !args.is_empty())
        .and_then(|owner| CompleteSubst::for_owner(db, owner, args.to_vec()).ok());
    written
        .into_iter()
        .filter_map(|written| match &subst {
            Some(subst) => written.substituted(db, subst),
            None => Some(written),
        })
        .collect()
}

fn prove_written_goals<'db>(
    db: &'db dyn HirAnalysisDb,
    solve_cx: TraitSolveCx<'db>,
    item: ItemKind<'db>,
    members: Members,
    param_owner: Option<GenericParamOwner<'db>>,
    args: &[TyId<'db>],
    proofs: &mut Vec<EvidenceId<'db>>,
) {
    let goals = written_type_trust_goals(db, item, members);
    if goals.is_empty() {
        return;
    }
    let subst = param_owner
        .filter(|_| !args.is_empty())
        .and_then(|owner| CompleteSubst::for_owner(db, owner, args.to_vec()).ok());
    for goal in goals {
        let goal = match &subst {
            Some(subst) => match substitute_complete(db, goal, subst) {
                Ok(instantiated) => instantiated,
                Err(_) => continue,
            },
            None => goal,
        };
        if !collect_flags(db, goal).contains(TyFlags::HAS_INVALID) {
            proofs.extend(prove(db, solve_cx, goal));
        }
    }
}

struct AdtCollector<'a, 'db> {
    db: &'db dyn HirAnalysisDb,
    include_abstract: bool,
    visited_tys: &'a mut FxHashSet<TyId<'db>>,
    seen: &'a mut FxHashSet<TyId<'db>>,
    work: Vec<(AdtDef<'db>, TyId<'db>)>,
}

impl<'db> TyVisitor<'db> for AdtCollector<'_, 'db> {
    fn db(&self) -> &'db dyn HirAnalysisDb {
        self.db
    }

    fn visit_ty(&mut self, ty: TyId<'db>) {
        if !self.visited_tys.insert(ty) {
            return;
        }
        // `walk_ty` visits curried partial `TyApp` nodes of multi-parameter
        // ADTs (e.g. `Result<E>` inside `Result<E, T>`); only record fully
        // applied concrete ADTs whose arguments match `adt.params`.
        if (self.include_abstract || !ty.has_param(self.db))
            && !ty.has_invalid(self.db)
            && let Some(adt) = ty.adt_def(self.db)
            && ty.generic_args(self.db).len() == adt.params(self.db).len()
            && self.seen.insert(ty)
        {
            self.work.push((adt, ty));
        }
        walk_ty(self, ty);
    }
}

/// Collects every struct or enum type referenced in `typed_body` with all its
/// arguments applied, and recursively the types of their instantiated fields.
/// A type with a generic parameter among its arguments is collected only when
/// `include_abstract`: the constants a declaration writes are the same for every
/// argument, so a use with abstract arguments reads them too.
pub(super) fn collect_concrete_adts<'db>(
    db: &'db dyn HirAnalysisDb,
    typed_body: &TypedBody<'db>,
    include_abstract: bool,
    seen: &mut FxHashSet<TyId<'db>>,
    found: &mut Vec<(AdtDef<'db>, TyId<'db>)>,
) -> bool {
    const MAX_CYCLIC_ADT_EXPANSIONS: usize = 64;
    const MAX_RECURSIVE_ADT_DEPTH: usize = 64;
    const MAX_PROJECTION_EXPANSION_DEPTH: usize = 64;
    const MAX_TOTAL_RECURSIVE_ADT_EXPANSIONS: usize = 4096;

    #[derive(Default)]
    struct CycleBudgetState<'db> {
        active_budgets: FxHashMap<AdtDef<'db>, FxHashMap<AdtDef<'db>, usize>>,
        cyclic_depth: usize,
        projection_depth: usize,
        total_recursive_expansions: usize,
    }

    impl<'db> CycleBudgetState<'db> {
        fn exit_adt(
            &mut self,
            scc_adt: Option<(AdtDef<'db>, AdtDef<'db>)>,
            via_cyclic_field: bool,
            via_projection: bool,
            prev_active: usize,
            restored_budget: Option<(AdtDef<'db>, FxHashMap<AdtDef<'db>, usize>)>,
        ) {
            if via_cyclic_field {
                self.cyclic_depth -= 1;
            }
            if via_projection {
                self.projection_depth -= 1;
            }
            if let Some((scc, adt)) = scc_adt {
                if prev_active == 0 {
                    if let Some(inner) = self.active_budgets.get_mut(&scc) {
                        inner.remove(&adt);
                        if inner.is_empty() {
                            self.active_budgets.remove(&scc);
                        }
                    }
                } else {
                    self.active_budgets
                        .entry(scc)
                        .or_default()
                        .insert(adt, prev_active);
                }
            }
            if let Some((s, prev)) = restored_budget {
                self.active_budgets.insert(s, prev);
            }
        }
    }

    let mut visited_tys = FxHashSet::default();
    let mut collector = AdtCollector {
        db,
        include_abstract,
        visited_tys: &mut visited_tys,
        seen,
        work: Vec::new(),
    };
    typed_body.visit_body_types(&mut collector);
    let initial = collector.work;
    if initial.is_empty() {
        return false;
    }

    let mut root_seen = FxHashSet::default();
    let root_adts: Vec<_> = initial
        .iter()
        .filter_map(|&(adt, _)| root_seen.insert(adt).then_some(adt))
        .collect();
    let mut growth = field_graph_growth(db, root_adts);

    enum Step<'db> {
        Enter {
            adt: AdtDef<'db>,
            ty: TyId<'db>,
            suspend_scc: Option<AdtDef<'db>>,
            via_cyclic_field: bool,
            via_projection: bool,
        },
        Leave {
            adt: AdtDef<'db>,
            scc_adt: Option<(AdtDef<'db>, AdtDef<'db>)>,
            via_cyclic_field: bool,
            via_projection: bool,
            prev_active: usize,
            restored_budget: Option<(AdtDef<'db>, FxHashMap<AdtDef<'db>, usize>)>,
        },
    }

    let mut truncated = false;
    let mut active_adts: FxHashMap<AdtDef<'db>, usize> = FxHashMap::default();
    let mut cycles = CycleBudgetState::default();
    let mut stack: Vec<Step<'db>> = initial
        .into_iter()
        .rev()
        .map(|(adt, ty)| Step::Enter {
            adt,
            ty,
            suspend_scc: None,
            via_cyclic_field: false,
            via_projection: false,
        })
        .collect();

    while let Some(step) = stack.pop() {
        let Step::Enter {
            adt,
            ty,
            suspend_scc,
            via_cyclic_field,
            via_projection,
        } = step
        else {
            if let Step::Leave {
                adt,
                scc_adt,
                via_cyclic_field,
                via_projection,
                prev_active,
                restored_budget,
            } = step
            {
                if let Some(count) = active_adts.get_mut(&adt) {
                    *count -= 1;
                    if *count == 0 {
                        active_adts.remove(&adt);
                    }
                }
                cycles.exit_adt(
                    scc_adt,
                    via_cyclic_field,
                    via_projection,
                    prev_active,
                    restored_budget,
                );
            }
            continue;
        };
        growth.ensure_classified(db, adt);
        // A growing type, rejected where it is defined, reaches a new type
        // through each field, so its fields are never searched.
        if growth.value_growing.contains(&adt) {
            found.push((adt, ty));
            continue;
        }
        let restored_budget =
            suspend_scc.and_then(|s| cycles.active_budgets.remove(&s).map(|prev| (s, prev)));
        let scc = growth.cyclic_scc.get(&adt).copied();
        let repeating_adt = active_adts.contains_key(&adt);
        let active = scc
            .and_then(|s| cycles.active_budgets.get(&s)?.get(&adt).copied())
            .unwrap_or(0);
        let recursive_cyclic = via_cyclic_field && repeating_adt;
        let recursive_projection = via_projection && repeating_adt;
        let is_recursive =
            (scc.is_some() && active > 0) || recursive_projection || recursive_cyclic;
        if (recursive_cyclic && cycles.cyclic_depth >= MAX_RECURSIVE_ADT_DEPTH)
            || (recursive_projection && cycles.projection_depth >= MAX_PROJECTION_EXPANSION_DEPTH)
            || (scc.is_some() && active >= MAX_CYCLIC_ADT_EXPANSIONS)
            || (is_recursive
                && cycles.total_recursive_expansions >= MAX_TOTAL_RECURSIVE_ADT_EXPANSIONS)
        {
            cycles.exit_adt(None, false, false, 0, restored_budget);
            truncated = true;
            continue;
        }
        found.push((adt, ty));
        if is_recursive {
            cycles.total_recursive_expansions += 1;
        }
        if recursive_cyclic {
            cycles.cyclic_depth += 1;
        }
        if recursive_projection {
            cycles.projection_depth += 1;
        }
        if let Some(scc) = scc {
            cycles
                .active_budgets
                .entry(scc)
                .or_default()
                .insert(adt, active + 1);
        }
        let args = ty.generic_args(db);
        let mut next_children = Vec::new();
        // Expand non-cyclic fields before cyclic non-growing fields, and
        // growing fields last, so finite nested instances and parameter
        // permutations are never cut off by a cyclic or growing sibling.
        for (cyclic_pass, growing_pass) in [(false, false), (true, false), (true, true)] {
            for (variant_idx, variant) in adt.fields(db).iter().enumerate() {
                for field_idx in 0..variant.num_types() {
                    let member = AdtCycleMember {
                        adt,
                        field_idx: variant_idx,
                        ty_idx: field_idx,
                    };
                    let is_growing_field = growth.growing_fields.contains(&member);
                    let is_cyclic_field =
                        growth.cyclic_fields.contains(&member) || is_growing_field;
                    if is_cyclic_field != cyclic_pass || is_growing_field != growing_pass {
                        continue;
                    }
                    let child_suspend = scc.filter(|_| !is_cyclic_field);
                    let mut collector = AdtCollector {
                        db,
                        include_abstract,
                        visited_tys: &mut visited_tys,
                        seen,
                        work: Vec::new(),
                    };
                    let raw_field_ty =
                        instantiate_adt_field_shape(db, adt, variant_idx, field_idx, args);
                    let field_ty = normalize_ty_preserving_validity(
                        db,
                        raw_field_ty,
                        adt.scope(db),
                        PredicateListId::empty_list(db),
                    );
                    let child_via_projection = field_ty != raw_field_ty;
                    field_ty.visit_with(&mut collector);
                    for (field_adt, field_ty) in collector.work {
                        if is_growing_field
                            && growth.field_growing.contains(&field_adt)
                            && (field_adt == adt || active_adts.contains_key(&field_adt))
                        {
                            found.push((field_adt, field_ty));
                            continue;
                        }
                        next_children.push((
                            field_adt,
                            field_ty,
                            child_suspend,
                            is_cyclic_field,
                            child_via_projection,
                        ));
                    }
                }
            }
        }
        if !next_children.is_empty() {
            *active_adts.entry(adt).or_insert(0) += 1;
            stack.push(Step::Leave {
                adt,
                scc_adt: scc.map(|s| (s, adt)),
                via_cyclic_field: recursive_cyclic,
                via_projection: recursive_projection,
                prev_active: active,
                restored_budget,
            });
            for (
                field_adt,
                field_ty,
                child_suspend,
                child_via_cyclic_field,
                child_via_projection,
            ) in next_children.into_iter().rev()
            {
                stack.push(Step::Enter {
                    adt: field_adt,
                    ty: field_ty,
                    suspend_scc: child_suspend,
                    via_cyclic_field: child_via_cyclic_field,
                    via_projection: child_via_projection,
                });
            }
        } else {
            cycles.exit_adt(
                scc.map(|s| (s, adt)),
                recursive_cyclic,
                recursive_projection,
                active,
                restored_budget,
            );
        }
    }
    truncated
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

/// Everything that entering `instance` records, whichever route enters it (the
/// machine, or extraction that inlines the body into a term): the unsafe code
/// its owner is, the `unsafe impl`s its proofs rely on, the constants its
/// typing and written types evaluated, and the constants written in the
/// declarations of the implementations it selects. The one list, so a route
/// cannot record less than another.
///
/// Body-level implementation reliance and selected implementation declarations
/// are charged at entry even when they only appear on untaken branches; this is
/// the documented fail-closed over-refusal in `docs/language/accesses.md` so no
/// desugared expression-level proof is skipped.
pub(crate) fn entry_evidence<'db>(
    db: &'db dyn HirAnalysisDb,
    instance: SemanticInstance<'db>,
) -> PackageEvidence<'db> {
    // Nothing inside the embedded libraries needs trust, and the graph is not
    // read for them (`within_embedded_libraries`).
    if instance_in_embedded_libraries(db, instance) {
        return PackageEvidence::default();
    }
    let watched = graph_unsafe_ingots(db, db.dependency_graph());
    if watched.is_empty() {
        return PackageEvidence::default();
    }
    let mut used = EvidenceBuilder::default();
    let owner = instance.key(db).owner(db);
    let author = owner.scope().ingot(db);
    if watched.contains(&author)
        && !common::stdlib::is_embedded_builtin(author.base(db))
        && let Some(site) = unsafe_entry_site(db, owner)
    {
        used.push(Reliance {
            author,
            user: owner,
            site,
            via: None,
        });
    }
    used.union(db, instance_impl_reliance(db, instance));
    used.union(db, instance_lowering_evidence(db, instance));
    used.union(db, instance_selected_impl_evidence(db, instance));
    used.finish(db)
}

/// The unsafe code that a call reaches: a place in the body of the called
/// function, or an `unsafe impl` that the call relies on.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash, SalsaValue)]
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
        if let Some((alias, _)) = graph
            .direct_dependencies(db, root)
            .into_iter()
            .find(|(_, dependency)| dependency == target)
        {
            return alias.to_string();
        }
        let reachable: HashSet<Url> = graph.dependency_urls(db, root).into_iter().collect();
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
        let reachable: HashSet<Url> = graph.dependency_urls(db, root).into_iter().collect();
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

#[cfg(test)]
mod tests {
    use super::*;
    use crate::{
        analysis::ty::{
            adt_def::AdtRef,
            ty_def::{PrimTy, TyBase, TyData},
        },
        core::adt_lower::lower_adt,
        test_db::HirAnalysisTestDb,
    };

    #[test]
    fn collect_concrete_adts_deduplicates_shared_type_dag() {
        let mut db = HirAnalysisTestDb::default();
        let file = db.new_stand_alone("shared_dag.fe".into(), "pub struct Pair<A, B> {}\n");
        let (module, _) = db.top_mod(file);
        db.assert_no_diags(module);
        let pair_adt = lower_adt(&db, AdtRef::Struct(module.all_structs(&db)[0]));
        let pair_base = TyId::adt(&db, pair_adt);
        let mut ty = TyId::new(&db, TyData::TyBase(TyBase::Prim(PrimTy::U8)));
        for _ in 0..30 {
            ty = TyId::app(&db, TyId::app(&db, pair_base, ty), ty);
        }
        let mut visited_tys = FxHashSet::default();
        let mut seen = FxHashSet::default();
        let mut collector = AdtCollector {
            db: &db,
            include_abstract: true,
            visited_tys: &mut visited_tys,
            seen: &mut seen,
            work: Vec::new(),
        };
        ty.visit_with(&mut collector);
        assert_eq!(collector.work.len(), 30);
        assert_eq!(visited_tys.len(), 62);
    }

    #[test]
    fn impl_obligation_closure_traverses_obligation_chain_in_order() {
        let mut db = HirAnalysisTestDb::default();
        let mut src = String::new();
        for i in 0..39 {
            let next = i + 1;
            src.push_str(&format!("pub trait T{i} {{ type Next: T{next} }}\n"));
        }
        src.push_str("pub trait T39 {}\n");
        for i in 0..40 {
            src.push_str(&format!("pub struct S{i} {{}}\n"));
        }
        for i in 0..39 {
            let next = i + 1;
            src.push_str(&format!("impl T{i} for S{i} {{ type Next = S{next} }}\n"));
        }
        src.push_str("impl T39 for S39 {}\n");

        let file = db.new_stand_alone("obligation_chain.fe".into(), &src);
        let (module, _) = db.top_mod(file);
        db.assert_no_diags(module);
        let impls = module.all_impl_traits(&db);
        assert_eq!(impls.len(), 40);
        let closure = impl_obligation_closure(&db, impls[0]);
        let closed_impls: Vec<_> = closure.iter().map(|&(selected, _)| selected).collect();
        assert_eq!(closed_impls, impls[1..]);
    }
}
