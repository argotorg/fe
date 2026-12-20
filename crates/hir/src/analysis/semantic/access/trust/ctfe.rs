//! Compile-time evaluation, declaration, and candidate-charge trust evidence.

use common::ingot::Ingot;
use rustc_hash::{FxHashMap, FxHashSet};
use salsa::SalsaValue;

use super::{
    reliance::{
        MAX_PROJECTION_EXPANSIONS, declared_members, drain_proofs_and_projections,
        expanded_row_members, impl_obligation_closure, instance_impl_reliance, prove_written_goals,
        push_unsafe_impls, subst_for_owner, walk_proofs, walk_selected_impls, written_sources,
    },
    unsafe_entry_site,
};
use crate::{
    analysis::{
        HirAnalysisDb,
        name_resolution::path_resolver::inherent_const_candidates,
        semantic::{
            SConst, SExpr, SStmtKind, SemOrigin, SemanticInstance, SemanticInstanceKey,
            ctfe::{
                CtfeConfig, EvidenceBuilder, PackageEvidence, Reliance, eval_const_ref,
                force_const_term_value, graph_unsafe_impl_ingots, graph_unsafe_ingots,
                instance_in_embedded_libraries, within_embedded_libraries,
            },
            diagnostics::SemanticDiagnosticSpan,
            instantiated_effect_env,
        },
        ty::{
            adt_def::{AdtRef, collect_concrete_adts},
            assoc_const::ConstLookupKind,
            const_ty::{
                ConstTyData, ConstTyId, ProjectionName, RecordedTerm, closed_parts_evidence,
                written_body_closed_parts_evidence,
            },
            evidence::{Evidence, prove},
            msg_variant_item_abi_evidence,
            subst::substitute_complete,
            trait_def::{ImplementorOrigin, TraitInstId, resolve_trait_impl_instance},
            trait_lower::lower_impl_trait_header,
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
                generic_default_evaluations, infer_body, member_requirements, msg_variant_hir_impl,
                recv_arm_resolution, where_predicate_bodies, written_const_span, written_consts_in,
                written_projection_sites, written_trait_defaults, written_type_consts,
                written_type_projected, written_type_trust_goals,
            },
            ty_def::{TyData, TyFlags, TyId},
            ty_lower::CompleteSubst,
            visitor::collect_flags,
        },
    },
    hir_def::{CallableDef, ExprId, GenericParamOwner, IdentId, ImplTrait, ItemKind},
    semantic::param_env,
    span::DynLazySpan,
    visitor::ItemMember,
};

/// A direct expression edge from a body whose own requirements are judged here.
pub(crate) type DirectCall<'db> = (SemanticInstanceKey<'db>, ExprId);

pub(crate) type TrustEntry<'db> = (
    SemOrigin<'db>,
    PackageEvidence<'db>,
    Option<DeclaredIn<'db>>,
);

pub(crate) fn instance_ctfe_evidence<'db>(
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
) -> Vec<TrustEntry<'db>> {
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
    let requester = key.owner(db).scope().ingot(db);
    for (row_item, row_member, row_subst) in expanded_row_members(db, key) {
        let mut used = EvidenceBuilder::default();
        for (evidence, _) in member_requirements(db, row_item, row_member, requester, row_subst) {
            used.union(db, evidence);
        }
        let evidence = used.finish(db);
        if !evidence.is_empty() {
            found.push((
                origin,
                evidence,
                Some(DeclaredIn {
                    ingot: row_item.top_mod(db).ingot(db),
                    judged_with: JudgedWith::Item(row_item),
                }),
            ));
        }
    }
    let reads = projected_assoc_ty_reads(db, key, typed_body);
    let (written_consts, truncated) = written_consts_of(db, key, typed_body);
    if truncated || reads.truncated {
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
    pub(crate) fn written_span(self, db: &'db dyn HirAnalysisDb) -> Option<DynLazySpan<'db>> {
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
    pub(crate) fn judged_evidence(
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
    if reads.truncated {
        judged.mark_incomplete_recursive_type();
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
pub(crate) fn declaration_judged<'db>(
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
fn declaration_judges_written_types(item: ItemKind<'_>) -> bool {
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
fn written_proofs_evidence<'db>(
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
    let mut pending_projections = Vec::new();
    prove_written_goals(
        db,
        solve_cx,
        item,
        Members::All,
        None,
        &[],
        true,
        &mut proofs,
        &mut pending_projections,
    );
    let user = BodyOwner::Const(constant);
    let mut relied = EvidenceBuilder::default();
    if drain_proofs_and_projections(
        db,
        solve_cx,
        proofs,
        pending_projections,
        true,
        &mut |implementation, args| {
            push_unsafe_impls(db, impl_ingots, user, implementation, &mut relied);
            relied.union(db, selection_evidence(db, implementation, args));
        },
    ) {
        relied.mark_incomplete_recursive_type();
    }
    relied.finish(db)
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
) -> Vec<TrustEntry<'db>> {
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
    if walk_selected_impls(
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
    ) {
        let mut incomplete = EvidenceBuilder::default();
        incomplete.mark_incomplete_recursive_type();
        found.push((origin, incomplete.finish(db), None));
    }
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
) -> Vec<TrustEntry<'db>> {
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
            .path_projection_goals()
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
        let adt_owner = adt.as_generic_param_owner(db);
        if !args.is_empty() {
            goals.extend(
                collect_constraints(db, adt_owner)
                    .instantiate(db, args)
                    .list(db)
                    .iter()
                    .map(|&goal| (goal, false)),
            );
        }
        let adt_item = match adt.adt_ref(db) {
            AdtRef::Struct(s) => ItemKind::Struct(s),
            AdtRef::Enum(e) => ItemKind::Enum(e),
        };
        let adt_subst = subst_for_owner(db, Some(adt_owner), args);
        let adt_trust_goals = written_type_trust_goals(db, adt_item, Members::All);
        goals.extend(
            adt_trust_goals
                .bounds
                .into_iter()
                .chain(
                    adt_trust_goals
                        .projections
                        .into_iter()
                        .map(|proj| proj.inst),
                )
                .filter_map(|goal| match &adt_subst {
                    Some(subst) => substitute_complete(db, goal, subst).ok(),
                    None => Some(goal),
                })
                .map(|goal| (goal, false)),
        );
        body.union(db, pin_charge(db, *ty, ingot).evidence);
    }
    let (param_owner, items) = written_sources(db, owner);
    let args = key.subst(db).generic_args(db);
    let subst = subst_for_owner(db, param_owner, args);
    let written: Vec<_> = items
        .into_iter()
        .map(|item| {
            let trust_goals = written_type_trust_goals(db, item, declared_members(db, owner, item));
            let goals = trust_goals
                .bounds
                .into_iter()
                .chain(trust_goals.projections.into_iter().map(|proj| proj.inst))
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
    let (closure, truncated) = impl_obligation_closure(db, implementation);
    if *truncated {
        used.mark_incomplete_recursive_type();
    }
    for (selected, selected_args) in closure {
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
    for (row_item, row_member, row_subst) in expanded_row_members(db, key) {
        for written in written_consts_in(db, row_item, Members::Only(row_member)) {
            if let Some(subst) = &row_subst {
                if let Some(inst) = written.substituted(db, subst) {
                    found.push(inst);
                }
            } else {
                found.push(written);
            }
        }
    }
    (found, truncated)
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
    /// Set when projection expansion reached `MAX_PROJECTION_EXPANSIONS`.
    truncated: bool,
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
    if found.truncated {
        used.mark_incomplete_recursive_type();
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
    for &(goal, name) in typed_body.path_projection_goals() {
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
    for (row_item, row_member, row_subst) in expanded_row_members(db, key) {
        for (goal, name) in written_type_projected(db, row_item, Members::Only(row_member)) {
            let goal = match &row_subst {
                Some(subst) => match substitute_complete(db, goal, subst) {
                    Ok(goal) => goal,
                    Err(_) => continue,
                },
                None => goal,
            };
            read_projection(db, solve_cx, goal, name, &mut found);
        }
    }
    let mut seen_adts = FxHashSet::default();
    let mut adts = Vec::new();
    if collect_concrete_adts(db, typed_body, true, &mut seen_adts, &mut adts) {
        found.truncated = true;
    }
    for (adt, ty) in adts {
        let adt_item = match adt.adt_ref(db) {
            AdtRef::Struct(s) => ItemKind::Struct(s),
            AdtRef::Enum(e) => ItemKind::Enum(e),
        };
        let projected = written_type_projected(db, adt_item, Members::All);
        for (goal, name) in substitute_projected(
            db,
            projected,
            Some(adt.as_generic_param_owner(db)),
            ty.generic_args(db),
        ) {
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
    let subst = subst_for_owner(db, param_owner, args);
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
    if reads.truncated {
        used.mark_incomplete_recursive_type();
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
    if found.visited.len() >= MAX_PROJECTION_EXPANSIONS {
        found.truncated = true;
        return;
    }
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
    let subst = subst_for_owner(db, param_owner, args);
    written
        .into_iter()
        .filter_map(|written| match &subst {
            Some(subst) => written.substituted(db, subst),
            None => Some(written),
        })
        .collect()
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
