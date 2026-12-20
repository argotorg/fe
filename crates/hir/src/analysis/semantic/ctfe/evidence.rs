//! Package evidence: which packages' `unsafe` code a compile-time
//! computation actually used.
//!
//! An evaluation returns its value together with the evidence it gathered.
//! The evidence is the union of the direct uses on the path that was
//! executed and the evidence of every sub-evaluation whose value was used,
//! so an unexecuted branch or callee contributes nothing. It is a function of
//! the evaluation's key, so it is cached with the value and does not depend
//! on request order or cache state. The policy that judges it lives in
//! `access::trust`; nothing here knows which packages a build trusts.
use common::ingot::Ingot;
use rustc_hash::FxHashSet;
use salsa::SalsaValue;

use crate::{
    analysis::{
        HirAnalysisDb,
        semantic::{SemOrigin, SemanticInstance, access::TrustSite},
        ty::{trait_resolution::candidates::CandidateOrigin, ty_check::BodyOwner},
    },
    hir_def::{BlockKind, Body, Expr, ExprId, HirIngot, Partial, StmtId, TopLevelMod},
    span::lazy_spans::{LazyBodySpan, LazyExprSpan, LazyStmtSpan},
    visitor::{Visitor, VisitorCtxt, walk_body, walk_expr, walk_stmt},
};

use super::outcome::EvalOutcome;

/// One package's unsafe code that an evaluation used: the package that wrote
/// it, the body that holds the unsafe code (or relies on the `unsafe impl`),
/// and where.
#[derive(Clone, Copy, Debug, PartialEq, Eq, Hash, SalsaValue)]
pub struct Reliance<'db> {
    pub author: Ingot<'db>,
    pub user: BodyOwner<'db>,
    pub site: TrustSite<'db>,
    /// The implementation whose header or `where` clause ran this code when it
    /// was compared with a requirement of the checked package (the candidate
    /// charge), if it is the reason the code ran.
    pub via: Option<CandidateOrigin<'db>>,
}

/// Why a permission check stopped before accounting for every dependency.
#[derive(Clone, Copy, Debug, Default, PartialEq, Eq, Hash, SalsaValue)]
pub struct IncompleteCharge {
    pub candidate_limit: bool,
    pub recursive_type_limit: bool,
}

impl IncompleteCharge {
    pub const NONE: Self = Self {
        candidate_limit: false,
        recursive_type_limit: false,
    };
    pub const CANDIDATE_LIMIT: Self = Self {
        candidate_limit: true,
        recursive_type_limit: false,
    };
    pub const RECURSIVE_TYPE_LIMIT: Self = Self {
        candidate_limit: false,
        recursive_type_limit: true,
    };

    pub fn is_incomplete(self) -> bool {
        self.candidate_limit || self.recursive_type_limit
    }

    pub fn union(self, other: Self) -> Self {
        Self {
            candidate_limit: self.candidate_limit || other.candidate_limit,
            recursive_type_limit: self.recursive_type_limit || other.recursive_type_limit,
        }
    }
}

#[salsa::interned]
#[derive(Debug)]
pub struct EvidenceSet<'db> {
    #[returns(ref)]
    pub entries: Box<[Reliance<'db>]>,
    /// The check stopped before it could account for every comparison or
    /// recursive type instantiation. This belongs to the request,
    /// independently of authors.
    #[returns(copy)]
    incomplete_charge: IncompleteCharge,
}

/// The packages whose unsafe code an evaluation used, one entry per author
/// package (the first found, in execution order). Empty is the common case
/// and costs nothing.
#[derive(Clone, Copy, Debug, Default, PartialEq, Eq, Hash, SalsaValue)]
pub struct PackageEvidence<'db>(Option<EvidenceSet<'db>>);

impl<'db> PackageEvidence<'db> {
    pub fn is_empty(self) -> bool {
        self.0.is_none()
    }

    /// Whether a worklist or recursive type walk exhausted its budget. The
    /// entries remain evidence of the sites reached before that point.
    pub fn incomplete_charge(self, db: &'db dyn HirAnalysisDb) -> bool {
        self.incomplete_charge_reason(db).is_incomplete()
    }

    /// Which budget exhaustion, if any, marked this evidence incomplete.
    pub fn incomplete_charge_reason(self, db: &'db dyn HirAnalysisDb) -> IncompleteCharge {
        self.0
            .map_or(IncompleteCharge::NONE, |set| set.incomplete_charge(db))
    }

    pub fn entries(self, db: &'db dyn HirAnalysisDb) -> &'db [Reliance<'db>] {
        match self.0 {
            Some(set) => set.entries(db),
            None => &[],
        }
    }

    /// The same evidence, each entry that has no implementation yet marked as
    /// run by `implementation`.
    pub(crate) fn through(
        self,
        db: &'db dyn HirAnalysisDb,
        implementation: CandidateOrigin<'db>,
    ) -> Self {
        if self.is_empty() {
            return self;
        }
        let mut marked = EvidenceBuilder {
            incomplete_charge: self.incomplete_charge_reason(db),
            ..EvidenceBuilder::default()
        };
        for &reliance in self.entries(db) {
            marked.push(Reliance {
                via: reliance.via.or(Some(implementation)),
                ..reliance
            });
        }
        marked.finish(db)
    }

    /// The evidence of the authors that `other` does not name: what remains of
    /// a use's evidence once the authors that a declaration already answered
    /// for are taken out.
    pub(crate) fn without_authors(self, db: &'db dyn HirAnalysisDb, other: Self) -> Self {
        if self.is_empty() || other.is_empty() {
            return self;
        }
        let owned = other.entries(db);
        let mut remaining = EvidenceBuilder {
            incomplete_charge: self.incomplete_charge_reason(db),
            ..EvidenceBuilder::default()
        };
        for &reliance in self.entries(db) {
            if !owned.iter().any(|entry| entry.author == reliance.author) {
                remaining.push(reliance);
            }
        }
        remaining.finish(db)
    }

    /// Replays cached evidence entries into the thread-local trust oracle when
    /// oracle recording is active for the current check scope.
    pub(crate) fn record_for_oracle(self, db: &'db dyn HirAnalysisDb) {
        if oracle::enabled() && !self.is_empty() {
            for &reliance in self.entries(db) {
                oracle::record(db, reliance.author);
            }
        }
    }
}

/// A value computed at compile time, with the evidence of the unsafe code
/// its computation used.
#[derive(Clone, Debug, PartialEq, Eq, Hash, SalsaValue)]
pub struct Evaluated<'db, T> {
    pub outcome: EvalOutcome<'db, T>,
    pub evidence: PackageEvidence<'db>,
}

impl<'db, T> Evaluated<'db, T> {
    pub fn new(outcome: EvalOutcome<'db, T>, evidence: PackageEvidence<'db>) -> Self {
        Self { outcome, evidence }
    }

    /// An outcome that ran nothing.
    pub fn without_evidence(outcome: EvalOutcome<'db, T>) -> Self {
        Self::new(outcome, PackageEvidence::default())
    }

    pub fn map<U>(
        self,
        f: impl FnOnce(EvalOutcome<'db, T>) -> EvalOutcome<'db, U>,
    ) -> Evaluated<'db, U> {
        Evaluated {
            outcome: f(self.outcome),
            evidence: self.evidence,
        }
    }
}

/// Evidence being gathered by one evaluation.
#[derive(Clone, Debug, Default)]
pub(crate) struct EvidenceBuilder<'db> {
    entries: Vec<Reliance<'db>>,
    incomplete_charge: IncompleteCharge,
}

impl<'db> EvidenceBuilder<'db> {
    pub(crate) fn mark_incomplete(&mut self, reason: IncompleteCharge) {
        self.incomplete_charge = self.incomplete_charge.union(reason);
    }

    pub(crate) fn mark_incomplete_charge(&mut self) {
        self.mark_incomplete(IncompleteCharge::CANDIDATE_LIMIT);
    }

    pub(crate) fn mark_incomplete_recursive_type(&mut self) {
        self.mark_incomplete(IncompleteCharge::RECURSIVE_TYPE_LIMIT);
    }

    /// Adds `reliance` unless an entry of its author is already present.
    pub(crate) fn push(&mut self, reliance: Reliance<'db>) {
        if !self
            .entries
            .iter()
            .any(|entry| entry.author == reliance.author)
        {
            self.entries.push(reliance);
        }
    }

    pub(crate) fn union(&mut self, db: &'db dyn HirAnalysisDb, evidence: PackageEvidence<'db>) {
        evidence.record_for_oracle(db);
        self.mark_incomplete(evidence.incomplete_charge_reason(db));
        for &reliance in evidence.entries(db) {
            self.push(reliance);
        }
    }

    pub(crate) fn union_builder(&mut self, other: &EvidenceBuilder<'db>) {
        self.mark_incomplete(other.incomplete_charge);
        for &reliance in &other.entries {
            self.push(reliance);
        }
    }

    pub(crate) fn snapshot(&self, db: &'db dyn HirAnalysisDb) -> PackageEvidence<'db> {
        if self.entries.is_empty() && !self.incomplete_charge.is_incomplete() {
            PackageEvidence::default()
        } else {
            if oracle::enabled() {
                for reliance in &self.entries {
                    oracle::record(db, reliance.author);
                }
            }
            PackageEvidence(Some(EvidenceSet::new(
                db,
                self.entries.clone().into_boxed_slice(),
                self.incomplete_charge,
            )))
        }
    }

    pub(crate) fn finish(self, db: &'db dyn HirAnalysisDb) -> PackageEvidence<'db> {
        if self.entries.is_empty() && !self.incomplete_charge.is_incomplete() {
            PackageEvidence::default()
        } else {
            if oracle::enabled() {
                for reliance in &self.entries {
                    oracle::record(db, reliance.author);
                }
            }
            PackageEvidence(Some(EvidenceSet::new(
                db,
                self.entries.into_boxed_slice(),
                self.incomplete_charge,
            )))
        }
    }
}

/// Why the evidence of an evaluation may be given to no judgment. A closed
/// list: a call of the evaluator that cannot hand its evidence to a result
/// names one of these, and each has an invariant and a fixture. An escaped
/// sink that receives evidence is watched by the oracle: the evaluator that
/// produced the evidence reported it when it finished, so a program whose
/// escaped evidence names a package that no check denied shows up as unjudged.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum Escape {
    /// The caller is checking a key that another recorded site evaluates in
    /// full, such as a declaration's constant or a written constant that the
    /// declaration check judges (`declaration_judged`).
    SameKeyRecordedElsewhere,
    /// The value is only printed, in a diagnostic or a name.
    PrintOnly,
    /// Inside the proof search of the trait solver (and the other users of
    /// unification) that return no result that could carry evidence.
    InsideSolver,
}

/// Where the evidence of an evaluation is handed: a parameter that every call
/// of the evaluator must be given, with no default. A query that evaluates
/// makes one with `for_query`, takes its evidence into its own result and
/// finishes it; a caller that cannot hand the evidence on names why with
/// `escape`. Dropping a `for_query` sink that holds evidence without finishing
/// it is reported by the oracle.
pub struct EvidenceSink<'db> {
    builder: EvidenceBuilder<'db>,
    escape: Option<(Escape, &'static std::panic::Location<'static>)>,
}

impl<'db> EvidenceSink<'db> {
    /// A sink whose evidence the creating query takes into its result.
    pub(crate) fn for_query() -> Self {
        Self {
            builder: EvidenceBuilder::default(),
            escape: None,
        }
    }

    /// A sink whose evidence goes to no judgment, for the stated reason. The
    /// oracle reports each place whose escaped sink receives evidence.
    #[track_caller]
    pub fn escape(reason: Escape) -> Self {
        Self {
            builder: EvidenceBuilder::default(),
            escape: Some((reason, std::panic::Location::caller())),
        }
    }

    pub(crate) fn union(&mut self, db: &'db dyn HirAnalysisDb, evidence: PackageEvidence<'db>) {
        if let Some((reason, location)) = self.escape
            && !evidence.is_empty()
            && oracle::enabled()
        {
            oracle::report_escaped(
                reason,
                location,
                evidence
                    .entries(db)
                    .iter()
                    .map(|reliance| reliance.author.base(db).to_string())
                    .collect(),
            );
        }
        self.builder.union(db, evidence);
    }

    /// The evidence gathered, which ends the sink.
    pub(crate) fn finish(mut self, db: &'db dyn HirAnalysisDb) -> PackageEvidence<'db> {
        std::mem::take(&mut self.builder).finish(db)
    }
}

impl Drop for EvidenceSink<'_> {
    fn drop(&mut self) {
        if self.escape.is_none()
            && (self.builder.incomplete_charge.is_incomplete() || !self.builder.entries.is_empty())
            && oracle::enabled()
        {
            eprintln!("trust-oracle: a sink dropped its evidence without finishing it");
        }
    }
}

/// The packages of the dependency graph, other than the embedded libraries,
/// that contain any `unsafe` fn, `unsafe impl` or `unsafe` block. When this
/// is empty no evaluation can use unsafe code of a package that needs trust.
#[salsa::tracked(returns(ref))]
pub fn graph_unsafe_ingots<'db>(
    db: &'db dyn HirAnalysisDb,
    graph: common::dependencies::DependencyGraph,
) -> FxHashSet<Ingot<'db>> {
    let workspace = db.workspace();
    let mut found = FxHashSet::default();
    for url in graph.petgraph(db).node_weights() {
        if common::stdlib::is_embedded_builtin(url) {
            continue;
        }
        let Some(ingot) = workspace.containing_ingot(db, url.clone()) else {
            continue;
        };
        if ingot_has_unsafe(db, ingot) {
            found.insert(ingot);
        }
    }
    found
}

/// The packages of the dependency graph, other than the embedded libraries,
/// that contain an `unsafe impl`.
#[salsa::tracked(returns(ref))]
pub fn graph_unsafe_impl_ingots<'db>(
    db: &'db dyn HirAnalysisDb,
    graph: common::dependencies::DependencyGraph,
) -> FxHashSet<Ingot<'db>> {
    let workspace = db.workspace();
    let mut found = FxHashSet::default();
    for url in graph.petgraph(db).node_weights() {
        if common::stdlib::is_embedded_builtin(url) {
            continue;
        }
        let Some(ingot) = workspace.containing_ingot(db, url.clone()) else {
            continue;
        };
        if ingot_has_unsafe_impl(db, ingot) {
            found.insert(ingot);
        }
    }
    found
}

/// Whether `top_mod` contains an `unsafe` function, `unsafe impl`, or `unsafe`
/// block, without forcing on-demand function bodies into HIR.
#[salsa::tracked(returns(copy))]
fn module_has_unsafe<'db>(db: &'db dyn HirAnalysisDb, top_mod: TopLevelMod<'db>) -> bool {
    if !top_mod.file(db).text(db).contains("unsafe") {
        return false;
    }
    let root = parser::SyntaxNode::new_root(
        crate::core::lower::parse_file_impl(db, top_mod)
            .root
            .clone(),
    );
    if root
        .descendants()
        .any(|node| node.kind() == parser::SyntaxKind::UnsafeExpr)
    {
        return true;
    }
    top_mod
        .all_impl_traits(db)
        .iter()
        .any(|implementation| implementation.is_unsafe(db))
        || top_mod.all_funcs(db).iter().any(|func| func.is_unsafe(db))
}

#[salsa::tracked(returns(copy))]
fn module_has_unsafe_impl<'db>(db: &'db dyn HirAnalysisDb, top_mod: TopLevelMod<'db>) -> bool {
    if !top_mod.file(db).text(db).contains("unsafe") {
        return false;
    }
    top_mod
        .all_impl_traits(db)
        .iter()
        .any(|implementation| implementation.is_unsafe(db))
}

#[salsa::tracked(returns(copy))]
fn ingot_has_unsafe<'db>(db: &'db dyn HirAnalysisDb, ingot: Ingot<'db>) -> bool {
    ingot
        .all_modules(db)
        .iter()
        .any(|&top_mod| module_has_unsafe(db, top_mod))
}

#[salsa::tracked(returns(copy))]
fn ingot_has_unsafe_impl<'db>(db: &'db dyn HirAnalysisDb, ingot: Ingot<'db>) -> bool {
    ingot
        .all_modules(db)
        .iter()
        .any(|&top_mod| module_has_unsafe_impl(db, top_mod))
}

/// The expressions and statements of a body that lie inside one of its
/// `unsafe` blocks.
#[derive(Clone, Debug, Default, PartialEq, Eq, SalsaValue)]
pub struct UnsafeRegions {
    exprs: FxHashSet<ExprId>,
    stmts: FxHashSet<StmtId>,
}

impl UnsafeRegions {
    pub fn contains_expr(&self, expr: ExprId) -> bool {
        self.exprs.contains(&expr)
    }

    pub fn contains_stmt(&self, stmt: StmtId) -> bool {
        self.stmts.contains(&stmt)
    }

    pub fn contains<'db>(&self, origin: SemOrigin<'db>) -> bool {
        match origin {
            SemOrigin::Expr(expr) => self.contains_expr(expr),
            SemOrigin::Stmt(stmt) => self.contains_stmt(stmt),
            SemOrigin::Pat(_) | SemOrigin::Body(_) | SemOrigin::Synthetic => false,
        }
    }
}

/// The `unsafe` blocks of `body` as sets of expressions and
/// statements, or `None` when the body has none.
#[salsa::tracked(returns(ref))]
pub fn unsafe_regions<'db>(db: &'db dyn HirAnalysisDb, body: Body<'db>) -> Option<UnsafeRegions> {
    if !body
        .exprs(db)
        .values()
        .any(|data| matches!(data, Partial::Present(Expr::Block(_, BlockKind::Unsafe))))
    {
        return None;
    }
    let mut collector = UnsafeRegionCollector {
        root: body,
        depth: 0,
        regions: UnsafeRegions::default(),
    };
    collector.visit_body(&mut VisitorCtxt::with_body(db, body), body);
    Some(collector.regions)
}

struct UnsafeRegionCollector<'db> {
    root: Body<'db>,
    depth: usize,
    regions: UnsafeRegions,
}

impl<'db> Visitor<'db> for UnsafeRegionCollector<'db> {
    fn visit_body(&mut self, ctxt: &mut VisitorCtxt<'db, LazyBodySpan<'db>>, body: Body<'db>) {
        // Expression and statement ids belong to one body: nested bodies
        // (array lengths) have their own owners.
        if body == self.root {
            walk_body(self, ctxt, body);
        }
    }

    fn visit_stmt(
        &mut self,
        ctxt: &mut VisitorCtxt<'db, LazyStmtSpan<'db>>,
        stmt: StmtId,
        _: &crate::hir_def::Stmt<'db>,
    ) {
        if self.depth > 0 {
            self.regions.stmts.insert(stmt);
        }
        walk_stmt(self, ctxt, stmt)
    }

    fn visit_expr(
        &mut self,
        ctxt: &mut VisitorCtxt<'db, LazyExprSpan<'db>>,
        expr: ExprId,
        data: &Expr<'db>,
    ) {
        let unsafe_block = matches!(data, Expr::Block(_, BlockKind::Unsafe));
        if unsafe_block {
            self.depth += 1;
        }
        if self.depth > 0 {
            self.regions.exprs.insert(expr);
        }
        walk_expr(self, ctxt, expr);
        if unsafe_block {
            self.depth -= 1;
        }
    }
}

/// A completeness check of the walk for test builds, run by setting
/// `FE_TRUST_ORACLE`: the packages whose unsafe code any evidence produced while
/// a package is checked names, so that the walk can report those that are
/// neither trusted nor denied (`UnsafeTrust::report_unjudged`). It reads
/// nothing a verdict uses and changes no result.
pub(crate) mod oracle {
    use std::{cell::RefCell, sync::OnceLock};

    use common::ingot::Ingot;
    use rustc_hash::FxHashSet;

    use crate::analysis::HirAnalysisDb;

    thread_local! {
        /// The escapes that received evidence, with the packages it names: printed
        /// at the end of the root's check for the packages that the root neither
        /// trusts nor denies (`UnsafeTrust::report_unjudged`).
        static ESCAPES: RefCell<Vec<(String, Vec<String>)>> = const { RefCell::new(Vec::new()) };
    }

    thread_local! {
        static RECORDING: std::cell::Cell<bool> = const { std::cell::Cell::new(true) };
    }

    /// Switches evidence recording. Enabling recording begins a fresh check
    /// scope for one workspace member, clearing prior member records so
    /// evidence from one member is never judged against another member's
    /// trust set. Disabling it keeps dependency diagnostics out of the
    /// recorded set.
    pub(crate) fn set_recording(on: bool) {
        if on {
            PRODUCED.with(|produced| produced.borrow_mut().clear());
            DENIED.with(|denied| denied.borrow_mut().clear());
            ESCAPES.with(|escapes| escapes.borrow_mut().clear());
            SEEN.with(|seen| seen.borrow_mut().clear());
            TAKEN.with(|taken| taken.borrow_mut().clear());
        }
        RECORDING.with(|recording| recording.set(on));
    }

    fn recording() -> bool {
        RECORDING.with(std::cell::Cell::get)
    }

    pub(crate) fn without_recording<T>(f: impl FnOnce() -> T) -> T {
        struct ResetRecording(bool);
        impl Drop for ResetRecording {
            fn drop(&mut self) {
                RECORDING.with(|recording| recording.set(self.0));
            }
        }
        let prev = RECORDING.with(|recording| {
            let prev = recording.get();
            recording.set(false);
            prev
        });
        let _reset = ResetRecording(prev);
        f()
    }

    thread_local! {
        static PRODUCED: RefCell<FxHashSet<String>> = RefCell::new(FxHashSet::default());
        static DENIED: RefCell<FxHashSet<String>> = RefCell::new(FxHashSet::default());
        static SEEN: RefCell<FxHashSet<(String, Vec<String>)>> =
            RefCell::new(FxHashSet::default());
        static TAKEN: RefCell<FxHashSet<String>> = RefCell::new(FxHashSet::default());
    }

    /// Notes that the current checked package denied the package at `url`.
    /// Records are scoped to one checked package and cleared when the next
    /// workspace member begins.
    pub(crate) fn record_denied(url: String) {
        DENIED.with(|denied| {
            denied.borrow_mut().insert(url);
        });
    }

    pub(crate) fn denied(url: &str) -> bool {
        DENIED.with(|denied| denied.borrow().contains(url))
    }

    #[cfg(test)]
    thread_local! {
        static FORCE_ENABLED: std::cell::Cell<bool> = const { std::cell::Cell::new(false) };
    }

    #[cfg(test)]
    pub(crate) struct TestOracleGuard(bool);

    #[cfg(test)]
    impl TestOracleGuard {
        pub(crate) fn enable() -> Self {
            let prev = FORCE_ENABLED.with(|flag| {
                let prev = flag.get();
                flag.set(true);
                prev
            });
            set_recording(true);
            Self(prev)
        }
    }

    #[cfg(test)]
    impl Drop for TestOracleGuard {
        fn drop(&mut self) {
            set_recording(true);
            FORCE_ENABLED.with(|flag| flag.set(self.0));
        }
    }

    pub(crate) fn enabled() -> bool {
        #[cfg(test)]
        if FORCE_ENABLED.with(std::cell::Cell::get) {
            return true;
        }
        static ON: OnceLock<bool> = OnceLock::new();
        *ON.get_or_init(|| std::env::var_os("FE_TRUST_ORACLE").is_some())
    }

    /// Whether the self-test is on (`FE_TRUST_ORACLE_SELFTEST=hide-use-denials`,
    /// with the check enabled): the denials of a use whose declaration judged
    /// something are left out of the record that the check compares evidence
    /// with. No verdict changes.
    pub(crate) fn selftest_hide_use_denials() -> bool {
        static ON: OnceLock<bool> = OnceLock::new();
        *ON.get_or_init(|| {
            enabled()
                && std::env::var("FE_TRUST_ORACLE_SELFTEST").is_ok_and(|v| v == "hide-use-denials")
        })
    }

    /// Reports once per place that an escaped sink received evidence: the
    /// evaluation ran unsafe code of a package, and nothing judges it here.
    pub(crate) fn report_escaped(
        reason: super::Escape,
        location: &'static std::panic::Location<'static>,
        authors: Vec<String>,
    ) {
        if !recording() {
            return;
        }
        // A site with the same packages is looked at once: the chain above it is
        // the point, and a different package at the same site is looked at again.
        let mut named = authors.clone();
        named.sort();
        named.dedup();
        let key = format!(
            "{}:{} {}",
            location.file(),
            location.line(),
            named.join(" ")
        );
        if !TAKEN.with(|taken| taken.borrow_mut().insert(key)) {
            return;
        }
        // The tracked queries above the escaped sink name where its evidence
        // would have to be carried to.
        let backtrace = std::backtrace::Backtrace::force_capture().to_string();
        let mut queries: Vec<&str> = Vec::new();
        for line in backtrace.lines() {
            if let Some(end) = line.find("_Configuration_") {
                let name = line[..end]
                    .rsplit(|c: char| !(c.is_alphanumeric() || c == '_'))
                    .next()
                    .unwrap_or("");
                if !name.is_empty() && queries.last() != Some(&name) {
                    queries.push(name);
                }
            }
        }
        let report = format!(
            "trust-oracle: evidence escaped ({reason:?}) at {}:{} via {}",
            location.file(),
            location.line(),
            queries.join(" > ")
        );
        if SEEN.with(|seen| seen.borrow_mut().insert((report.clone(), named))) {
            ESCAPES.with(|escapes| escapes.borrow_mut().push((report, authors)));
        }
    }

    pub(crate) fn record<'db>(db: &'db dyn HirAnalysisDb, author: Ingot<'db>) {
        if !recording() {
            return;
        }
        PRODUCED.with(|produced| {
            produced.borrow_mut().insert(author.base(db).to_string());
        });
    }

    /// The escapes that received evidence, with the packages it names.
    pub(crate) fn escapes() -> Vec<(String, Vec<String>)> {
        ESCAPES.with(|escapes| escapes.borrow().clone())
    }

    /// The packages (by location) that evidence has named so far.
    pub(crate) fn produced() -> Vec<String> {
        PRODUCED.with(|produced| {
            let mut found: Vec<String> = produced.borrow().iter().cloned().collect();
            found.sort();
            found
        })
    }
}

/// Whether code in `origin`, naming only what `what` holds, sees nothing but
/// the embedded libraries: `origin` is one of them, and every type, trait and
/// function that `what` names lies in one. Such code sees only the
/// implementations of the embedded libraries (the implementations visible to a
/// trait goal are those of the ingot it is solved in and of the ingots of the
/// types it names), so no package that needs trust can be relied on by it. The
/// answer does not read the dependency graph: a build of the embedded libraries
/// stays valid when a user's package changes. Anything not plainly inside them
/// (a closure, a constant not yet evaluated) makes the answer `false`.
pub fn within_embedded_libraries<'db, T>(
    db: &'db dyn HirAnalysisDb,
    origin: Ingot<'db>,
    what: &T,
) -> bool
where
    T: crate::analysis::ty::visitor::TyVisitable<'db> + ?Sized,
{
    use crate::analysis::ty::{
        const_ty::{ConstTyData, ConstTyId},
        ty_def::{AssocTy, ClosureTy, TyId},
        visitor::{TyVisitor, walk_assoc_ty, walk_const_ty, walk_ty},
    };

    struct Embedded<'db> {
        db: &'db dyn HirAnalysisDb,
        visited: FxHashSet<TyId<'db>>,
        only: bool,
    }
    impl<'db> Embedded<'db> {
        fn ingot(&mut self, ingot: Ingot<'db>) {
            self.only &= common::stdlib::is_embedded_builtin(ingot.base(self.db));
        }
    }
    impl<'db> TyVisitor<'db> for Embedded<'db> {
        fn db(&self) -> &'db dyn HirAnalysisDb {
            self.db
        }
        fn visit_ty(&mut self, ty: TyId<'db>) {
            if !self.only || !self.visited.insert(ty) {
                return;
            }
            walk_ty(self, ty);
        }
        fn visit_app(&mut self, abs: TyId<'db>, arg: TyId<'db>) {
            if !self.only {
                return;
            }
            self.visit_ty(abs);
            if self.only {
                self.visit_ty(arg);
            }
        }
        fn visit_adt(&mut self, adt: crate::analysis::ty::adt_def::AdtDef<'db>) {
            self.ingot(adt.ingot(self.db));
        }
        fn visit_contract(&mut self, contract: crate::hir_def::Contract<'db>) {
            self.ingot(contract.top_mod(self.db).ingot(self.db));
        }
        fn visit_func(&mut self, func: crate::hir_def::CallableDef<'db>) {
            self.ingot(func.ingot(self.db));
        }
        fn visit_closure(&mut self, _: ClosureTy<'db>) {
            self.only = false;
        }
        fn visit_assoc_ty(&mut self, assoc_ty: &AssocTy<'db>) {
            if !self.only {
                return;
            }
            self.ingot(assoc_ty.trait_.def(self.db).top_mod(self.db).ingot(self.db));
            if self.only {
                walk_assoc_ty(self, assoc_ty);
            }
        }
        fn visit_const_ty(&mut self, const_ty: &ConstTyId<'db>) {
            if !self.only {
                return;
            }
            if matches!(const_ty.data(self.db), ConstTyData::UnEvaluated { .. }) {
                self.only = false;
                return;
            }
            walk_const_ty(self, const_ty);
        }
    }

    if !common::stdlib::is_embedded_builtin(origin.base(db)) {
        return false;
    }
    let mut embedded = Embedded {
        db,
        visited: FxHashSet::default(),
        only: true,
    };
    what.visit_with(&mut embedded);
    embedded.only
}

/// Whether `instance` sees nothing but the embedded libraries
/// (`within_embedded_libraries`): its owner, and its arguments, effect
/// providers and impl environment, and the proofs the call supplies, which
/// select only implementations written there.
#[salsa::tracked(returns(copy))]
pub fn instance_in_embedded_libraries<'db>(
    db: &'db dyn HirAnalysisDb,
    instance: SemanticInstance<'db>,
) -> bool {
    let key = instance.key(db);
    within_embedded_libraries(db, key.owner(db).scope().ingot(db), &key)
        && key
            .evidence(db)
            .entries(db)
            .iter()
            .flatten()
            .all(|&evidence| evidence_in_embedded_libraries(db, evidence))
}

/// Whether the proof `evidence` selects only implementations written in the
/// embedded libraries (the types it names are visited with the instance).
#[salsa::tracked(returns(copy))]
fn evidence_in_embedded_libraries<'db>(
    db: &'db dyn HirAnalysisDb,
    evidence: crate::analysis::ty::evidence::EvidenceId<'db>,
) -> bool {
    use crate::analysis::ty::{evidence::Evidence, trait_def::ImplementorOrigin};
    match evidence.data(db) {
        Evidence::Assumption(_) => true,
        Evidence::Impl {
            selected, conds, ..
        } => {
            (match selected.origin(db) {
                ImplementorOrigin::Hir(implementation) => common::stdlib::is_embedded_builtin(
                    implementation.top_mod(db).ingot(db).base(db),
                ),
                // A contract's own implementation is a user's.
                ImplementorOrigin::VirtualContract(_) => false,
                // A callable's implementation and the structural ones are the
                // compiler's; the types they name are visited with the key.
                ImplementorOrigin::Assumption
                | ImplementorOrigin::Callable
                | ImplementorOrigin::Structural => true,
            }) && conds
                .iter()
                .all(|&cond| evidence_in_embedded_libraries(db, cond))
        }
    }
}

#[cfg(test)]
mod charge_tests {
    use super::*;
    use crate::test_db::HirAnalysisTestDb;

    #[test]
    fn incomplete_charge_survives_union_and_author_subtraction() {
        let db = HirAnalysisTestDb::default();
        let mut initial = EvidenceBuilder::default();
        initial.mark_incomplete_charge();
        let mut joined = EvidenceBuilder::default();
        joined.union_builder(&initial);
        let incomplete = joined.finish(&db);
        assert!(!incomplete.is_empty());
        assert!(incomplete.entries(&db).is_empty());
        let mut sink = EvidenceSink::for_query();
        sink.union(&db, incomplete.without_authors(&db, incomplete));
        assert_eq!(sink.finish(&db), incomplete);
        assert!(incomplete.incomplete_charge(&db));
        assert_eq!(
            incomplete.incomplete_charge_reason(&db),
            IncompleteCharge::CANDIDATE_LIMIT
        );

        let mut rec = EvidenceBuilder::default();
        rec.mark_incomplete_recursive_type();
        let rec_ev = rec.finish(&db);
        assert_eq!(
            rec_ev.incomplete_charge_reason(&db),
            IncompleteCharge::RECURSIVE_TYPE_LIMIT
        );
    }

    #[test]
    fn within_embedded_libraries_deduplicates_shared_type_dag() {
        use common::stdlib::HasBuiltinCore;

        use crate::{
            analysis::ty::adt_def::AdtRef, analysis::ty::ty_def::TyId, core::adt_lower::lower_adt,
        };

        let mut db = HirAnalysisTestDb::default();
        let file = db.new_stand_alone("user_dag.fe".into(), "pub struct User {}\n");
        let (module, _) = db.top_mod(file);
        let user = module.all_structs(&db)[0];
        let user_ty = TyId::adt(&db, lower_adt(&db, AdtRef::Struct(user)));

        let mut cur = TyId::u8(&db);
        for _ in 0..30 {
            cur = TyId::tuple_with_elems(&db, &[cur, cur]);
        }
        assert!(within_embedded_libraries(&db, db.builtin_core(), &cur));

        let mut mixed = TyId::tuple_with_elems(&db, &[cur, user_ty]);
        for _ in 0..10 {
            mixed = TyId::tuple_with_elems(&db, &[mixed, cur]);
        }
        assert!(!within_embedded_libraries(&db, db.builtin_core(), &mixed));
    }

    #[test]
    fn evidence_in_embedded_libraries_memoizes_shared_proof_dag() {
        use crate::analysis::ty::{
            adt_def::AdtRef,
            evidence::{Evidence, EvidenceId},
            trait_def::{ImplementorId, ImplementorOrigin, TraitInstId},
            ty_def::TyId,
        };
        use crate::core::adt_lower::lower_adt;
        use common::indexmap::IndexMap;

        let mut db = HirAnalysisTestDb::default();
        let file = db.new_stand_alone(
            "proof_dag.fe".into(),
            "pub struct User {}\npub trait Tr {}\nimpl Tr for User {}\n",
        );
        let (module, _) = db.top_mod(file);
        let user = module.all_structs(&db)[0];
        let user_ty = TyId::adt(&db, lower_adt(&db, AdtRef::Struct(user)));
        let tr = module.all_traits(&db)[0];
        let user_impl = module.all_impl_traits(&db)[0];
        let inst = TraitInstId::new_simple(&db, tr, vec![user_ty]);

        let structural = ImplementorId::new(
            &db,
            inst,
            Vec::new(),
            IndexMap::new(),
            ImplementorOrigin::Structural,
        );
        let mut embedded_dag = EvidenceId::new(
            &db,
            Evidence::Impl {
                selected: structural,
                instantiated: structural,
                conds: Vec::new(),
            },
        );
        for _ in 0..30 {
            embedded_dag = EvidenceId::new(
                &db,
                Evidence::Impl {
                    selected: structural,
                    instantiated: structural,
                    conds: vec![embedded_dag, embedded_dag],
                },
            );
        }
        assert!(evidence_in_embedded_libraries(&db, embedded_dag));

        let user_origin = ImplementorId::new(
            &db,
            inst,
            Vec::new(),
            IndexMap::new(),
            ImplementorOrigin::Hir(user_impl),
        );
        let user_leaf = EvidenceId::new(
            &db,
            Evidence::Impl {
                selected: user_origin,
                instantiated: user_origin,
                conds: Vec::new(),
            },
        );
        let mut mixed_dag = EvidenceId::new(
            &db,
            Evidence::Impl {
                selected: structural,
                instantiated: structural,
                conds: vec![embedded_dag, user_leaf],
            },
        );
        for _ in 0..10 {
            mixed_dag = EvidenceId::new(
                &db,
                Evidence::Impl {
                    selected: structural,
                    instantiated: structural,
                    conds: vec![mixed_dag, embedded_dag],
                },
            );
        }
        assert!(!evidence_in_embedded_libraries(&db, mixed_dag));
    }

    #[test]
    fn module_has_unsafe_detects_headers_and_blocks_without_lowering_bodies() {
        let mut db = HirAnalysisTestDb::default();
        let safe = db.new_stand_alone(
            "safe_only.fe".into(),
            "// unsafe comment\n\
             pub unsafe trait Marker {}\n\
             pub fn safe() -> usize { 1 }\n",
        );
        let (safe_mod, _) = db.top_mod(safe);
        assert!(!module_has_unsafe(&db, safe_mod));
        assert!(!module_has_unsafe_impl(&db, safe_mod));

        let unsafe_fn = db.new_stand_alone(
            "unsafe_fn.fe".into(),
            "pub unsafe fn raw() -> usize { 1 }\n",
        );
        let (unsafe_fn_mod, _) = db.top_mod(unsafe_fn);
        assert!(module_has_unsafe(&db, unsafe_fn_mod));
        assert!(!module_has_unsafe_impl(&db, unsafe_fn_mod));

        let unsafe_impl = db.new_stand_alone(
            "unsafe_impl.fe".into(),
            "pub unsafe trait Tag {}\n\
             pub struct S {}\n\
             unsafe impl Tag for S {}\n",
        );
        let (unsafe_impl_mod, _) = db.top_mod(unsafe_impl);
        assert!(module_has_unsafe(&db, unsafe_impl_mod));
        assert!(module_has_unsafe_impl(&db, unsafe_impl_mod));

        let unsafe_block = db.new_stand_alone(
            "unsafe_block.fe".into(),
            "pub fn f() -> usize { unsafe { 1 } }\n",
        );
        let (unsafe_block_mod, _) = db.top_mod(unsafe_block);
        assert!(module_has_unsafe(&db, unsafe_block_mod));
        assert!(!module_has_unsafe_impl(&db, unsafe_block_mod));

        let unsafe_const = db.new_stand_alone(
            "unsafe_const.fe".into(),
            "pub const C: usize = unsafe { 1 }\n",
        );
        let (unsafe_const_mod, _) = db.top_mod(unsafe_const);
        assert!(module_has_unsafe(&db, unsafe_const_mod));
        assert!(!module_has_unsafe_impl(&db, unsafe_const_mod));
    }

    #[test]
    fn oracle_replays_cached_evidence_after_recording_reset() {
        use crate::{
            analysis::semantic::{GenericSubst, ctfe::eval_body_owner_const},
            analysis::ty::ty_check::BodyOwner,
            hir_def::ItemKind,
        };

        use common::{
            InputDb,
            dependencies::{DependencyAlias, DependencyArguments},
            stdlib::{HasBuiltinCore, HasBuiltinStd},
        };

        let _guard = oracle::TestOracleGuard::enable();
        let mut db = HirAnalysisTestDb::default();
        db.initialize_builtin_core();
        db.initialize_builtin_std();
        let base_url = url::Url::parse("file:///cached_oracle/").expect("valid base url");
        let index = db.workspace();
        index.touch(
            &mut db,
            base_url.join("fe.toml").expect("fe.toml url"),
            Some("[ingot]\nname = \"cached_oracle\"\nversion = \"0.1.0\"\n".to_string()),
        );
        let file = index.touch(
            &mut db,
            base_url.join("src/lib.fe").expect("lib.fe url"),
            Some(
                "unsafe const fn raw() -> usize { 7 }\n\
                 pub const K: usize = unsafe { raw() }\n"
                    .to_string(),
            ),
        );
        db.dependency_graph().add_dependency(
            &mut db,
            &base_url,
            &base_url,
            DependencyAlias::new("self_dep"),
            DependencyArguments::default(),
        );
        let (module, _) = db.top_mod(file);
        let k = module
            .all_items(&db)
            .iter()
            .find_map(|item| match item {
                ItemKind::Const(c) if c.name(&db).to_opt().is_some_and(|n| n.data(&db) == "K") => {
                    Some(c)
                }
                _ => None,
            })
            .expect("const K");
        let owner = BodyOwner::Const(*k);
        let subst = GenericSubst::none(&db);
        let expected_author = module.ingot(&db).base(&db).to_string();

        let first = eval_body_owner_const(&db, owner, subst);
        assert!(!first.evidence.is_empty());
        assert_eq!(oracle::produced(), vec![expected_author.clone()]);

        // Simulate moving to another workspace member: oracle recording resets,
        // while Salsa's cached `eval_body_owner_const` entry stays warm.
        oracle::set_recording(true);
        assert!(oracle::produced().is_empty());

        let cached = eval_body_owner_const(&db, owner, subst);
        assert_eq!(cached, first);
        assert_eq!(oracle::produced(), vec![expected_author]);
    }
}
