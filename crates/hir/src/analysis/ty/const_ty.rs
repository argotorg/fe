use std::cell::OnceCell;

use num_bigint::{BigInt, BigUint, Sign};
use num_traits::{One, Zero};

use crate::core::hir_def::{
    BinOp, Body, Const, Expr, ExprId, GenericParamOwner, IdentId, ImplTrait, IntegerId, LitKind,
    Partial, PathId, Stmt, UnOp,
};
use salsa::SalsaValue;

use super::const_expr::{ConstExpr, ConstExprId, ConstInvocation, pretty_print_un_op};
use super::{
    assoc_const::{AssocConstUse, InherentConstUse},
    const_check::const_body_language_failure,
    diagnostics::{BodyDiag, FuncBodyDiag},
    evidence::EvidenceList,
    fold::{TyFoldable, TyFolder},
    generic_defaults::{DefaultApplication, default_param_of_body},
    normalize::{normalize_ty_with_observations, normalize_with_trait_evidence},
    subst::substitute_complete,
    trait_def::{ResolvedImplInstance, TraitInstId, selected_assoc_const_body_template},
    trait_resolution::{
        Selection, TraitSolveCx, constraint::collect_constraints_with_observations,
    },
    ty_check::{BodyOwner, infer_body},
    ty_def::{InvalidCause, TyId, TyParam, TyVar, int_literal_fits_prim},
    ty_error::first_invalid_ty_cause,
    ty_lower::{
        CompleteSubst, ParamBasis, ParamDomainId, ParamKey, SourceParamIndex, SubstError,
        collect_generic_params, param_schema,
    },
    unify::UnificationTable,
    visitor::{TyVisitable, TyVisitor},
};
use crate::analysis::{
    HirAnalysisDb,
    diagnostics::{DiagnosticVoucher, SpannedHirAnalysisDb, revealed_const_fault_with_span},
    name_resolution::{PathRes, resolve_path, resolve_path_with_minter},
    semantic::{
        BinaryOp, ConstDesc, ConstRepr, CtfeConfig, CtfeError, EffectProviderSubst, EvalFailure,
        EvalOutcome, GenericSubst, ImplEnv, PrimitiveFault, SConst, SemConstId, SemConstScalar,
        SemConstValue, SemOrigin, SemanticDiagnosticSpan, SemanticInstanceKey, UnaryOp,
        VariantIndex, VerifiedConstValueId, const_computation_for_instance, enum_const,
        eval_body_owner_const_with_evidence, execute_source_int_binary, execute_source_int_unary,
        force_const_description_with_observations, force_const_term_value_with_observations,
        int_const, int_ty_shape, normalize_int_to_shape, sem_const_from_ty,
    },
    ty::trait_resolution::PredicateListId,
    ty::ty_def::{ArgumentFailure, ArgumentFailureOrigin, Kind, TyBase, TyData, TyVarSort},
};
use crate::hir_def::{CallableDef, ItemKind, scope_graph::ScopeId};
use crate::span::DynLazySpan;
use common::diagnostics::{CompleteDiagnostic, DiagnosticPass, GlobalErrorCode};
use common::indexmap::{IndexMap, IndexSet};
use rustc_hash::{FxHashMap, FxHashSet};

#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub enum ConstCanonMode {
    Stored,
    Identity,
    Display,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub enum TypePrintMode {
    Symbolic,
    Concrete,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub struct ConstCanonEnv<'db> {
    pub scope: ScopeId<'db>,
    pub assumptions: PredicateListId<'db>,
    pub assoc_evidence: Option<TraitInstId<'db>>,
}

impl<'db> ConstCanonEnv<'db> {
    pub fn new(
        scope: ScopeId<'db>,
        assumptions: PredicateListId<'db>,
        assoc_evidence: Option<TraitInstId<'db>>,
    ) -> Self {
        Self {
            scope,
            assumptions,
            assoc_evidence,
        }
    }

    fn without_assoc_evidence(self) -> Self {
        Self {
            assoc_evidence: None,
            ..self
        }
    }

    fn apply_assoc_evidence<T>(self, db: &'db dyn HirAnalysisDb, value: T) -> T
    where
        T: TyFoldable<'db>,
    {
        if let Some(inst) = self.assoc_evidence {
            normalize_with_trait_evidence(db, value, self.scope, inst)
        } else {
            value
        }
    }
}

/// A callable's input: its receiver, a value parameter or an effect.
#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Hash, SalsaValue)]
pub enum CallableInputOrigin {
    Receiver,
    ValueParam(usize),
    Effect(usize),
}

/// Whether lowering evaluates anonymous const bodies now or keeps them as
/// typed-later metadata.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub(crate) enum ConstBodyLowering {
    Eager,
    Deferred,
}

/// How the caller will use the final segment of a constructor path.
#[derive(Debug)]
pub(crate) enum ConstructorUse<'db> {
    /// Local type values supply arguments to a declaration or an alias.
    DynamicApplication,
    /// A splice supplies arguments to the named declaration after quotation.
    QuotedApplication,
    /// Prefer ordinary defaults when the result has the expected kind.
    TypeValue(Kind<'db>),
}

/// Policy for lowering types and paths.
#[derive(Debug)]
pub(crate) struct LoweringContext<'db> {
    /// Parent segments still resolve with their own arguments and defaults.
    pub(crate) constructor_head: Option<(PathId<'db>, ConstructorUse<'db>)>,
    const_bodies: ConstBodyLowering,
    /// The impl whose associated type this lowering lowers: there `Self::A`
    /// is the impl's own binding of `A`.
    impl_assoc_type: Option<ImplTrait<'db>>,
    /// Every path segment this lowering resolved, in resolution order, when
    /// the caller asked for them (`recording_resolutions`).
    resolutions: Option<std::cell::RefCell<Vec<(PathId<'db>, PathRes<'db>)>>>,
    formed_types: Option<std::cell::RefCell<Vec<TyId<'db>>>>,
    const_dependencies: Option<Box<std::cell::RefCell<Vec<TyId<'db>>>>>,
    /// Set while lowering resolves a path that an anonymous constant's body
    /// writes (`without_recording`).
    recording_paused: std::cell::Cell<bool>,
    observations: std::cell::Cell<crate::analysis::semantic::access::trust::EvalObservations<'db>>,
}

impl<'db> LoweringContext<'db> {
    pub(crate) fn constructor_use(&self, path: PathId<'db>) -> Option<&ConstructorUse<'db>> {
        let (head, usage) = self.constructor_head.as_ref()?;
        (*head == path).then_some(usage)
    }

    pub(crate) fn new() -> Self {
        Self::for_const_bodies(ConstBodyLowering::Eager)
    }

    /// Creates lowering state for an item signature. Const bodies stay as
    /// typed-later metadata so candidate discovery never depends on body type
    /// checking or trait selection.
    pub(crate) fn deferred() -> Self {
        Self::for_const_bodies(ConstBodyLowering::Deferred)
    }

    pub(crate) fn for_const_bodies(const_bodies: ConstBodyLowering) -> Self {
        Self {
            const_bodies,
            constructor_head: None,
            impl_assoc_type: None,
            resolutions: None,
            formed_types: None,
            const_dependencies: None,
            recording_paused: std::cell::Cell::new(false),
            observations: std::cell::Cell::new(
                crate::analysis::semantic::access::trust::EvalObservations::EMPTY,
            ),
        }
    }

    pub(crate) fn record_observations(
        &self,
        db: &'db dyn HirAnalysisDb,
        observations: crate::analysis::semantic::access::trust::EvalObservations<'db>,
    ) {
        if !observations.is_empty() {
            self.observations
                .set(self.observations.get().union(db, observations));
        }
    }

    pub(crate) fn observations(
        &self,
    ) -> crate::analysis::semantic::access::trust::EvalObservations<'db> {
        self.observations.get()
    }

    /// Makes this lowering lower an associated type of `impl_trait`.
    pub(crate) fn for_impl_assoc_type(mut self, impl_trait: ImplTrait<'db>) -> Self {
        self.impl_assoc_type = Some(impl_trait);
        self
    }

    pub(crate) fn impl_assoc_type(&self) -> Option<ImplTrait<'db>> {
        self.impl_assoc_type
    }

    /// Makes this lowering keep every path segment it resolves, with the
    /// resolution, for `into_resolutions`.
    pub(crate) fn recording_resolutions(mut self) -> Self {
        self.resolutions = Some(Default::default());
        self.recording_formed_types()
    }

    pub(crate) fn recording_formed_types(mut self) -> Self {
        self.formed_types = Some(Default::default());
        self
    }

    pub(crate) fn recording_const_dependencies(mut self) -> Self {
        self.const_dependencies = Some(Default::default());
        self
    }

    pub(crate) fn records_const_dependencies(&self) -> bool {
        self.const_dependencies.is_some()
    }

    pub(crate) fn record_const_dependencies(&self, record: impl FnOnce(&mut Vec<TyId<'db>>)) {
        if let Some(dependencies) = &self.const_dependencies {
            record(&mut dependencies.borrow_mut());
        }
    }

    pub(crate) fn record_const_operand(
        &self,
        db: &'db dyn HirAnalysisDb,
        operand: TyId<'db>,
        expected: Option<TyId<'db>>,
    ) {
        self.record_const_dependencies(|out| {
            let operand = match (operand.data(db), expected) {
                (TyData::ConstTy(value), Some(expected)) => {
                    TyId::const_ty(db, value.with_ty(db, expected))
                }
                _ => operand,
            };
            out.push(operand);
        });
    }

    pub(crate) fn take_const_dependencies(&self) -> Vec<TyId<'db>> {
        self.const_dependencies
            .as_ref()
            .map_or_else(Vec::new, |deps| deps.take())
    }

    pub(crate) fn record_const_resolution(
        &self,
        db: &'db dyn HirAnalysisDb,
        resolution: &PathRes<'db>,
    ) {
        self.record_const_dependencies(|out| {
            if let PathRes::TyAlias(_, _, Some(args)) = resolution {
                out.extend(args.iter().copied());
            }
            match resolution {
                PathRes::Trait(inst) => {
                    out.extend(inst.args(db).iter().copied().skip(1));
                    out.extend(inst.assoc_type_bindings(db).values().copied());
                }
                PathRes::TraitMethod(inst, _) | PathRes::TraitConst(_, inst, _) => {
                    out.extend(inst.args(db).iter().copied());
                    out.extend(inst.assoc_type_bindings(db).values().copied());
                }
                _ => {}
            }
            resolution.clone().map_over_ty(|ty| {
                out.push(ty);
                ty
            });
        });
    }

    pub(crate) fn record_formed_types(&self, collect: impl FnOnce(&mut Vec<TyId<'db>>)) {
        if let Some(terms) = &self.formed_types
            && !self.recording_paused.get()
        {
            collect(&mut terms.borrow_mut());
        }
    }

    pub(crate) fn take_formed_types(&self) -> Vec<TyId<'db>> {
        self.formed_types
            .as_ref()
            .map_or_else(Vec::new, |types| types.take())
    }

    /// Called by path resolution for each segment it resolves.
    pub(crate) fn record_resolution(&self, path: PathId<'db>, res: &PathRes<'db>) {
        if let Some(resolutions) = &self.resolutions
            && !self.recording_paused.get()
        {
            resolutions.borrow_mut().push((path, res.clone()));
        }
    }

    /// Runs `resolve` without recording its resolutions. A path written in
    /// an anonymous constant's body belongs to that body, whose inference
    /// records it, so a type lowering that reads the constant does not.
    pub(crate) fn without_recording<R>(&self, resolve: impl FnOnce() -> R) -> R {
        let paused = self.recording_paused.replace(true);
        let result = resolve();
        self.recording_paused.set(paused);
        result
    }

    pub(crate) fn into_resolutions(self) -> Vec<(PathId<'db>, PathRes<'db>)> {
        self.resolutions
            .map(std::cell::RefCell::into_inner)
            .unwrap_or_default()
    }

    pub(crate) fn const_bodies(&self) -> ConstBodyLowering {
        self.const_bodies
    }
}

fn pretty_print_const_arg<'db>(db: &'db dyn HirAnalysisDb, ty: TyId<'db>) -> String {
    match ty.data(db) {
        TyData::ConstTy(const_ty) if matches!(const_ty.data(db), ConstTyData::TyParam(param, _) if param.is_normal()) =>
        {
            let ConstTyData::TyParam(param, _) = const_ty.data(db) else {
                unreachable!()
            };
            param.name.data(db).to_string()
        }
        _ => ty.pretty_print(db).to_string(),
    }
}

fn generic_const_param_display_map<'db>(
    db: &'db dyn HirAnalysisDb,
    body: Body<'db>,
    generic_args: &[TyId<'db>],
) -> FxHashMap<IdentId<'db>, String> {
    if generic_args.is_empty() {
        return FxHashMap::default();
    }
    let Some(owner) = body
        .scope()
        .parent_item(db)
        .and_then(GenericParamOwner::from_item_opt)
    else {
        return FxHashMap::default();
    };

    super::ty_lower::collect_generic_params(db, owner)
        .params(db)
        .iter()
        .copied()
        .enumerate()
        .filter_map(|(idx, param_ty)| {
            let TyData::ConstTy(const_ty) = param_ty.data(db) else {
                return None;
            };
            let ConstTyData::TyParam(param, _) = const_ty.data(db) else {
                return None;
            };
            generic_args
                .get(idx)
                .map(|arg| (param.name, pretty_print_const_arg(db, *arg)))
        })
        .collect()
}

fn pretty_print_const_body_expr<'db>(
    db: &'db dyn HirAnalysisDb,
    body: Body<'db>,
    expr_id: crate::hir_def::ExprId,
    generic_param_display: &FxHashMap<IdentId<'db>, String>,
) -> Option<String> {
    ConstBodyExprPrinter {
        db,
        body,
        generic_param_display,
    }
    .pretty_print(expr_id)
}

struct ConstBodyExprPrinter<'a, 'db> {
    db: &'db dyn HirAnalysisDb,
    body: Body<'db>,
    generic_param_display: &'a FxHashMap<IdentId<'db>, String>,
}

impl<'a, 'db> ConstBodyExprPrinter<'a, 'db> {
    fn pretty_print(&self, expr_id: crate::hir_def::ExprId) -> Option<String> {
        let Partial::Present(expr) = expr_id.data(self.db, self.body) else {
            return None;
        };

        match expr {
            Expr::Lit(lit) => Some(lit.pretty_print(self.db)),
            Expr::Path(path) if path.is_present() => Some(self.pretty_print_path(path.unwrap())),
            Expr::Call(callee, args) => {
                let callee = self.pretty_print(*callee)?;
                let args = args
                    .iter()
                    .map(|arg| self.pretty_print(arg.expr))
                    .collect::<Option<Vec<_>>>()?;
                Some(format!("{callee}({})", args.join(", ")))
            }
            Expr::Bin(lhs, rhs, op) if !matches!(op, BinOp::Index) => {
                let lhs = self.pretty_print(*lhs)?;
                let rhs = self.pretty_print(*rhs)?;
                Some(format!("({lhs} {} {rhs})", op.pretty_print()))
            }
            Expr::Un(expr, op) => Some(pretty_print_un_op(*op, self.pretty_print(*expr)?)),
            Expr::Cast(expr, to) => Some(format!(
                "({} as {})",
                self.pretty_print(*expr)?,
                to.to_opt()?.pretty_print(self.db)
            )),
            Expr::Block(stmts, _) if stmts.len() == 1 => match stmts[0].data(self.db, self.body) {
                Partial::Present(Stmt::Expr(tail_expr)) => self.pretty_print(*tail_expr),
                Partial::Present(_) | Partial::Absent => None,
            },
            _ => None,
        }
    }

    fn pretty_print_path(&self, path: PathId<'db>) -> String {
        if path.parent(self.db).is_none()
            && let Some(ident) = path.as_ident(self.db)
            && let Some(replacement) = self.generic_param_display.get(&ident)
        {
            replacement.clone()
        } else {
            path.pretty_print(self.db)
        }
    }
}

/// Optional scalar reduction. A reached fault remains in the original term
/// for a required force to diagnose with its source occurrence.
pub fn evaluate_type_level_int_const_expr<'db>(
    db: &'db dyn HirAnalysisDb,
    expr: ConstExprId<'db>,
    expected_ty: TyId<'db>,
) -> Option<ConstTyId<'db>> {
    evaluate_type_level_int_const_expr_with_observations(db, expr, expected_ty).0
}

pub(crate) fn evaluate_type_level_int_const_expr_with_observations<'db>(
    db: &'db dyn HirAnalysisDb,
    expr: ConstExprId<'db>,
    expected_ty: TyId<'db>,
) -> (
    Option<ConstTyId<'db>>,
    crate::analysis::semantic::access::trust::EvalObservations<'db>,
) {
    let empty = crate::analysis::semantic::access::trust::EvalObservations::EMPTY;
    if !matches!(
        expr.data(db),
        ConstExpr::ArithBinOp { .. }
            | ConstExpr::UnOp { .. }
            | ConstExpr::Cast { .. }
            | ConstExpr::Compare { .. }
            | ConstExpr::Select { .. }
    ) {
        return (None, empty);
    }
    let term = ConstTyId::new(db, ConstTyData::Abstract(expr, expected_ty));
    let (outcome, obs) = force_const_term_value_with_observations(
        db,
        term,
        CtfeConfig::default(),
        SemOrigin::Synthetic,
    );
    let evaluated = match outcome {
        EvalOutcome::Ready(value) => Some(const_ty_from_sem_const(db, value.value())),
        EvalOutcome::Blocked(_) | EvalOutcome::Failed(_) => None,
    };
    (evaluated, obs)
}

/// Evaluate a specialized const without changing the identity of its owner.
pub(crate) fn demand_concrete_specialized_const_ty<'db>(
    db: &'db dyn HirAnalysisDb,
    const_ty: TyId<'db>,
    expected: TyId<'db>,
) -> Option<ConstTyId<'db>> {
    let TyData::ConstTy(const_ty) = const_ty.data(db) else {
        return None;
    };
    let evaluated = const_ty.evaluate(db, Some(expected));
    if let ConstTyData::Abstract(expr, expected_ty) = evaluated.data(db)
        && let Some(concrete) = evaluate_type_level_int_const_expr(db, *expr, *expected_ty)
    {
        Some(concrete)
    } else {
        Some(evaluated)
    }
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub enum ConcreteArrayLengthError<'db> {
    Invalid(InvalidCause<'db>),
    Mismatch,
}

/// Resolve an array extent from its canonical layout term and source-preserving
/// term. The latter supplies a diagnostic cause when eager lowering has reduced
/// the anonymous body to an abstract arithmetic expression.
pub fn demand_concrete_array_length<'db>(
    db: &'db dyn HirAnalysisDb,
    canonical: TyId<'db>,
    source: TyId<'db>,
) -> Result<Option<BigInt>, ConcreteArrayLengthError<'db>> {
    fn one<'db>(
        db: &'db dyn HirAnalysisDb,
        ty: TyId<'db>,
    ) -> Result<Option<BigInt>, ConcreteArrayLengthError<'db>> {
        if let Some(cause) = first_invalid_ty_cause(db, ty) {
            return Err(ConcreteArrayLengthError::Invalid(cause));
        }
        let TyData::ConstTy(const_ty) = ty.data(db) else {
            return Ok(None);
        };
        if matches!(
            const_ty.data(db),
            ConstTyData::TyParam(..) | ConstTyData::TyVar(..)
        ) {
            return Ok(None);
        }
        let evaluated = demand_concrete_specialized_const_ty(db, ty, const_ty.ty(db))
            .expect("array length is a const type");
        if let Some(cause) = first_invalid_ty_cause(db, evaluated.ty(db)) {
            return Err(ConcreteArrayLengthError::Invalid(cause));
        }
        Ok(evaluated.integer_value(db))
    }

    let source_len = one(db, source)?;
    let canonical_len = if source == canonical {
        source_len.clone()
    } else {
        one(db, canonical)?
    };
    if canonical_len.is_some() && source_len.is_some() && canonical_len != source_len {
        Err(ConcreteArrayLengthError::Mismatch)
    } else {
        Ok(canonical_len.or(source_len))
    }
}

pub(crate) fn ty_is_fully_ground<'db>(db: &'db dyn HirAnalysisDb, ty: TyId<'db>) -> bool {
    ty_is_ground(db, ty, false)
}

/// A constructor's nominal formals can stand for themselves in a reflected
/// type. Constants still need fully resolved values and captures.
pub(crate) fn reflection_ground<'db>(db: &'db dyn HirAnalysisDb, ty: TyId<'db>) -> bool {
    ty_is_ground(db, ty, true)
}

// Deferred const captures can share entire constructed type subgraphs.
#[salsa::tracked(returns(copy))]
fn ty_is_ground<'db>(db: &'db dyn HirAnalysisDb, ty: TyId<'db>, allow_nominal: bool) -> bool {
    use crate::hir_def::{ItemKind, scope_graph::ScopeId};
    match ty.data(db) {
        TyData::TyParam(param) => {
            allow_nominal
                && matches!(
                    param.owner,
                    ScopeId::Item(ItemKind::Struct(_) | ItemKind::Enum(_))
                )
        }
        TyData::TyVar(_)
        | TyData::AssocTy(_)
        | TyData::TypeEval(_)
        | TyData::QualifiedTy(_)
        | TyData::Invalid(_) => false,
        TyData::TyApp(abs, arg) => {
            ty_is_ground(db, *abs, allow_nominal) && ty_is_ground(db, *arg, allow_nominal)
        }
        TyData::ConstTy(const_ty) => const_ty_is_fully_ground(db, *const_ty),
        TyData::TyBase(_) | TyData::Never => true,
    }
}

fn trait_inst_is_fully_ground<'db>(db: &'db dyn HirAnalysisDb, inst: TraitInstId<'db>) -> bool {
    ty_is_fully_ground(db, inst.self_ty(db))
        && inst
            .args(db)
            .iter()
            .copied()
            .all(|arg| ty_is_fully_ground(db, arg))
        && inst
            .assoc_type_bindings(db)
            .values()
            .copied()
            .all(|ty| ty_is_fully_ground(db, ty))
}

fn sem_const_is_fully_ground<'db>(db: &'db dyn HirAnalysisDb, value: SemConstId<'db>) -> bool {
    match value.value(db) {
        SemConstValue::Unit => true,
        SemConstValue::Type(ty) => ty_is_fully_ground(db, ty.represented),
        SemConstValue::Meta { ty, .. } => ty_is_fully_ground(db, *ty),
        SemConstValue::Scalar { ty, .. } => ty_is_fully_ground(db, *ty),
        SemConstValue::Description(term) => const_ty_is_fully_ground(db, *term),
        SemConstValue::Tuple { ty, elems } | SemConstValue::Array { ty, elems } => {
            ty_is_fully_ground(db, *ty)
                && elems
                    .iter()
                    .copied()
                    .all(|elem| sem_const_is_fully_ground(db, elem))
        }
        SemConstValue::Struct { ty, fields } | SemConstValue::Enum { ty, fields, .. } => {
            ty_is_fully_ground(db, *ty)
                && fields
                    .iter()
                    .copied()
                    .all(|field| sem_const_is_fully_ground(db, field))
        }
    }
}

fn const_expr_is_fully_ground<'db>(db: &'db dyn HirAnalysisDb, expr: ConstExprId<'db>) -> bool {
    struct GroundCheck<'db> {
        db: &'db dyn HirAnalysisDb,
        ground: bool,
    }

    impl<'db> TyVisitor<'db> for GroundCheck<'db> {
        fn db(&self) -> &'db dyn HirAnalysisDb {
            self.db
        }

        fn visit_ty(&mut self, ty: TyId<'db>) {
            self.ground &= ty_is_fully_ground(self.db, ty);
        }
    }

    match expr.data(db) {
        ConstExpr::Invocation(invocation) => {
            let mut check = GroundCheck { db, ground: true };
            invocation.key.visit_with(&mut check);
            invocation.args.visit_with(&mut check);
            check.ground
        }
        ConstExpr::ArithBinOp { lhs, rhs, .. }
        | ConstExpr::Compare { lhs, rhs, .. }
        | ConstExpr::ArrayRepeat {
            value: lhs,
            len: rhs,
        }
        | ConstExpr::ArrayIndex {
            array: lhs,
            index: rhs,
        } => ty_is_fully_ground(db, *lhs) && ty_is_fully_ground(db, *rhs),
        ConstExpr::Select {
            cond,
            then,
            otherwise,
        } => [cond, then, otherwise]
            .into_iter()
            .all(|ty| ty_is_fully_ground(db, *ty)),
        ConstExpr::UnOp { expr, .. }
        | ConstExpr::Cast { expr, .. }
        | ConstExpr::Field { value: expr, .. } => ty_is_fully_ground(db, *expr),
        ConstExpr::TraitConst(assoc) => trait_inst_is_fully_ground(db, assoc.inst()),
        ConstExpr::InherentConst(use_) => ty_is_fully_ground(db, use_.receiver_ty()),
    }
}

struct CanonicalizeInvocation<'db> {
    env: ConstCanonEnv<'db>,
    mode: ConstCanonMode,
    observations: crate::analysis::semantic::access::trust::EvalObservations<'db>,
}

impl<'db> CanonicalizeInvocation<'db> {
    fn new(env: ConstCanonEnv<'db>, mode: ConstCanonMode) -> Self {
        Self {
            env,
            mode,
            observations: crate::analysis::semantic::access::trust::EvalObservations::EMPTY,
        }
    }
}

impl<'db> TyFolder<'db> for CanonicalizeInvocation<'db> {
    fn fold_ty(&mut self, db: &'db dyn HirAnalysisDb, ty: TyId<'db>) -> TyId<'db> {
        let (ty, obs) = canonicalize_ty_for_mode_with_observations(db, ty, self.env, self.mode);
        self.observations = self.observations.union(db, obs);
        ty
    }
}

fn canonicalize_const_expr_for_mode_with_observations<'db>(
    db: &'db dyn HirAnalysisDb,
    expr: ConstExprId<'db>,
    env: ConstCanonEnv<'db>,
    mode: ConstCanonMode,
    observations: &mut crate::analysis::semantic::access::trust::EvalObservations<'db>,
) -> ConstExprId<'db> {
    let mut canon_ty = |ty| {
        let (ty, obs) = canonicalize_ty_for_mode_with_observations(db, ty, env, mode);
        *observations = observations.union(db, obs);
        ty
    };
    match expr.data(db) {
        ConstExpr::Invocation(invocation) => {
            let mut folder = CanonicalizeInvocation::new(env, mode);
            let res = ConstExprId::new(
                db,
                ConstExpr::Invocation(ConstInvocation {
                    key: invocation.key.fold_with(db, &mut folder),
                    args: invocation.args.clone().fold_with(db, &mut folder),
                }),
            );
            *observations = observations.union(db, folder.observations);
            res
        }
        ConstExpr::ArithBinOp { op, lhs, rhs } => ConstExprId::new(
            db,
            ConstExpr::ArithBinOp {
                op: *op,
                lhs: canon_ty(*lhs),
                rhs: canon_ty(*rhs),
            },
        ),
        ConstExpr::UnOp { op, expr } => ConstExprId::new(
            db,
            ConstExpr::UnOp {
                op: *op,
                expr: canon_ty(*expr),
            },
        ),
        ConstExpr::Cast { expr, to } => ConstExprId::new(
            db,
            ConstExpr::Cast {
                expr: canon_ty(*expr),
                to: canon_ty(*to),
            },
        ),
        ConstExpr::Compare { op, lhs, rhs } => ConstExprId::new(
            db,
            ConstExpr::Compare {
                op: *op,
                lhs: canon_ty(*lhs),
                rhs: canon_ty(*rhs),
            },
        ),
        ConstExpr::Select {
            cond,
            then,
            otherwise,
        } => ConstExprId::new(
            db,
            ConstExpr::Select {
                cond: canon_ty(*cond),
                then: canon_ty(*then),
                otherwise: canon_ty(*otherwise),
            },
        ),
        ConstExpr::ArrayRepeat { value, len } => ConstExprId::new(
            db,
            ConstExpr::ArrayRepeat {
                value: canon_ty(*value),
                len: canon_ty(*len),
            },
        ),
        ConstExpr::ArrayIndex { array, index } => ConstExprId::new(
            db,
            ConstExpr::ArrayIndex {
                array: canon_ty(*array),
                index: canon_ty(*index),
            },
        ),
        ConstExpr::Field { value, index } => ConstExprId::new(
            db,
            ConstExpr::Field {
                value: canon_ty(*value),
                index: *index,
            },
        ),
        ConstExpr::TraitConst(assoc) => ConstExprId::new(
            db,
            ConstExpr::TraitConst(env.apply_assoc_evidence(db, *assoc)),
        ),
        ConstExpr::InherentConst(use_) => ConstExprId::new(
            db,
            ConstExpr::InherentConst(env.apply_assoc_evidence(db, *use_)),
        ),
    }
}

/// Unification identifies an associated or inherent const use by its trait
/// and arguments (or impl and receiver) and name, not by the bound it was found
/// through: `T::LEN` is the same constant under `T: Len` and `T: Len<Item = u8>`.
/// The scope and assumptions it is solved under only decide how evaluation
/// finds it.
pub(crate) enum RebaseConstUseEnv<'db> {
    /// The comparison form, once evaluation has used the environment: the
    /// root of the ingot defining the constant (the trait's, or the inherent
    /// impl's) and no assumptions, so the uses one constant gets in different
    /// items and ingots compare equal. Once its implementing type is known, a
    /// use selects the same impl from any origin: coherence keeps a trait's
    /// impls in the trait's ingot or the implementing type's.
    Identity,
    /// A stored constraint's use, which is evaluated later: the root of the
    /// ingot it was written in, where selection for a generic `Self` starts
    /// (a downstream blanket impl lives there), and the predicates, in
    /// comparison form, that its parameters reach. Selecting the use's impl
    /// only proves predicates whose subject is built from those parameters,
    /// or from parameters that such predicates mention; the rest of the list
    /// is not evidence, and solving under it would evaluate its constants.
    Stored(StoredPredicates<'db>),
}

pub(crate) struct StoredPredicates<'db> {
    /// Each predicate with the parameters it mentions.
    predicates: Vec<(TraitInstId<'db>, FxHashSet<TyParam<'db>>)>,
    /// The predicates whose subject mentions each parameter.
    by_subject: FxHashMap<TyParam<'db>, Vec<usize>>,
    /// The predicates whose subject mentions no parameter, which every use
    /// reaches.
    unconditional: Vec<usize>,
}

/// The generic parameters `value` mentions.
fn mentioned_params<'db>(
    db: &'db dyn HirAnalysisDb,
    value: &impl TyVisitable<'db>,
) -> FxHashSet<TyParam<'db>> {
    struct Params<'db> {
        db: &'db dyn HirAnalysisDb,
        found: FxHashSet<TyParam<'db>>,
    }

    impl<'db> TyVisitor<'db> for Params<'db> {
        fn db(&self) -> &'db dyn HirAnalysisDb {
            self.db
        }

        fn visit_param(&mut self, param: &TyParam<'db>) {
            self.found.insert(param.clone());
        }

        fn visit_const_param(&mut self, param: &TyParam<'db>, const_ty_ty: TyId<'db>) {
            self.found.insert(param.clone());
            self.visit_ty(const_ty_ty);
        }
    }

    let mut params = Params {
        db,
        found: FxHashSet::default(),
    };
    value.visit_with(&mut params);
    params.found
}

impl<'db> RebaseConstUseEnv<'db> {
    /// The environment a list's uses are stored with: its predicates in
    /// comparison form, which cannot refer back to the list, together with
    /// the bounds they imply, such as `T: Gate` from `W: Witness<Item = T>`
    /// where `Witness::Item: Gate`, whose subject differs from theirs.
    pub(crate) fn stored(
        db: &'db dyn HirAnalysisDb,
        predicates: impl IntoIterator<Item = TraitInstId<'db>>,
    ) -> Self {
        let predicates = PredicateListId::new(
            db,
            predicates
                .into_iter()
                .map(|inst| inst.fold_with(db, &mut Self::Identity))
                .collect::<Vec<_>>(),
        );
        let mut stored = StoredPredicates {
            predicates: Vec::new(),
            by_subject: FxHashMap::default(),
            unconditional: Vec::new(),
        };
        for (idx, &inst) in predicates.extend_all_bounds(db).list(db).iter().enumerate() {
            let subject_params = mentioned_params(db, &inst.self_ty(db));
            if subject_params.is_empty() {
                stored.unconditional.push(idx);
            }
            for param in subject_params {
                stored.by_subject.entry(param).or_default().push(idx);
            }
            stored.predicates.push((inst, mentioned_params(db, &inst)));
        }
        Self::Stored(stored)
    }

    /// The scope and assumptions a use written at `origin` of a constant
    /// defined at `defining` gets, given the parameters the use mentions.
    fn env(
        &self,
        db: &'db dyn HirAnalysisDb,
        origin: ScopeId<'db>,
        defining: ScopeId<'db>,
        mut reached: FxHashSet<TyParam<'db>>,
    ) -> (ScopeId<'db>, PredicateListId<'db>) {
        let (scope, assumptions) = match self {
            Self::Identity => (defining, PredicateListId::empty_list(db)),
            Self::Stored(stored) => {
                // Each reached parameter reaches the predicates whose subject
                // mentions it, which reach the parameters they mention.
                let mut kept = vec![false; stored.predicates.len()];
                let mut pending = stored.unconditional.clone();
                let mut frontier: Vec<_> = reached.iter().cloned().collect();
                loop {
                    while let Some(param) = frontier.pop() {
                        pending.extend(stored.by_subject.get(&param).into_iter().flatten());
                    }
                    let Some(idx) = pending.pop() else { break };
                    if !std::mem::replace(&mut kept[idx], true) {
                        frontier.extend(
                            stored.predicates[idx]
                                .1
                                .iter()
                                .filter(|&param| reached.insert(param.clone()))
                                .cloned(),
                        );
                    }
                }
                let kept = stored
                    .predicates
                    .iter()
                    .zip(kept)
                    .filter_map(|((inst, _), kept)| kept.then_some(*inst))
                    .collect::<Vec<_>>();
                (origin, PredicateListId::new(db, kept))
            }
        };
        (
            ScopeId::Item(ItemKind::TopMod(scope.ingot_view(db).root_mod_at(db))),
            assumptions,
        )
    }
}

impl<'db> TyFolder<'db> for RebaseConstUseEnv<'db> {
    fn fold_const_context_key(
        &mut self,
        db: &'db dyn HirAnalysisDb,
        key: SemanticInstanceKey<'db>,
    ) -> SemanticInstanceKey<'db> {
        // An empty context needs no rebasing; the owner supplies its own
        // declared bounds. Adding the stored list would introduce unrelated
        // sibling bounds into every retained source key.
        if key.impl_env(db).assumptions(db).is_empty(db) {
            return key.super_fold_with(db, self);
        }
        // A retained computation's source and call frames carry selection
        // contexts too. Never fold the old assumptions: they can contain the
        // bound currently being collected, making every cycle grow another
        // copy of its provenance. Preserve the selected body and witnesses.
        let env = key.impl_env(db);
        let key = SemanticInstanceKey::of(
            db,
            key.owner(db),
            key.subst(db),
            key.effect_providers(db),
            ImplEnv::new(
                db,
                env.normalization_scope(db),
                PredicateListId::empty_list(db),
                env.witnesses(db).clone(),
            ),
            key.evidence(db),
        )
        .super_fold_with(db, self);
        let (scope, assumptions) = self.env(
            db,
            env.normalization_scope(db),
            key.owner(db).scope(),
            mentioned_params(db, &key),
        );
        SemanticInstanceKey::of(
            db,
            key.owner(db),
            key.subst(db),
            key.effect_providers(db),
            ImplEnv::new(
                db,
                scope,
                assumptions,
                key.impl_env(db).witnesses(db).clone(),
            ),
            key.evidence(db),
        )
    }

    fn fold_ty(&mut self, db: &'db dyn HirAnalysisDb, ty: TyId<'db>) -> TyId<'db> {
        // A use's environment is replaced, never folded: it can hold the
        // whole list the use was lowered under.
        let TyData::ConstTy(const_ty) = ty.data(db) else {
            return ty.super_fold_with(db, self);
        };
        let ConstTyData::Abstract(expr, expected_ty) = const_ty.data(db) else {
            return ty.super_fold_with(db, self);
        };
        let rebased = match expr.data(db) {
            ConstExpr::TraitConst(use_) => {
                let inst = use_.inst();
                let inst = TraitInstId::new_simple(db, inst.def(db), inst.args(db).clone())
                    .fold_with(db, self);
                let (scope, assumptions) = self.env(
                    db,
                    use_.origin_scope(),
                    inst.def(db).scope(),
                    mentioned_params(db, &inst),
                );
                ConstExpr::TraitConst(AssocConstUse::new(scope, assumptions, inst, use_.name()))
            }
            ConstExpr::InherentConst(use_) => {
                let receiver_ty = use_.receiver_ty().fold_with(db, self);
                let (scope, assumptions) = self.env(
                    db,
                    use_.origin_scope(),
                    use_.impl_().scope(),
                    mentioned_params(db, &receiver_ty),
                );
                ConstExpr::InherentConst(InherentConstUse::new(
                    scope,
                    assumptions,
                    use_.impl_(),
                    receiver_ty,
                    use_.name(),
                ))
            }
            _ => return ty.super_fold_with(db, self),
        };
        let expected_ty = expected_ty.fold_with(db, self);
        TyId::const_ty(
            db,
            ConstTyId::new(
                db,
                ConstTyData::Abstract(ConstExprId::new(db, rebased), expected_ty),
            ),
        )
    }
}

pub fn evaluate_type_level_const_expr<'db>(
    db: &'db dyn HirAnalysisDb,
    expr: ConstExprId<'db>,
    expected_ty: TyId<'db>,
    env: ConstCanonEnv<'db>,
) -> Option<ConstTyId<'db>> {
    let mut obs = crate::analysis::semantic::access::trust::EvalObservations::EMPTY;
    evaluate_type_level_const_expr_with_observations(db, expr, expected_ty, env, &mut obs)
}

fn evaluate_type_level_const_expr_with_observations<'db>(
    db: &'db dyn HirAnalysisDb,
    expr: ConstExprId<'db>,
    expected_ty: TyId<'db>,
    env: ConstCanonEnv<'db>,
    observations: &mut crate::analysis::semantic::access::trust::EvalObservations<'db>,
) -> Option<ConstTyId<'db>> {
    let expr = canonicalize_const_expr_for_mode_with_observations(
        db,
        expr,
        env,
        ConstCanonMode::Identity,
        observations,
    );
    if expr.is_opaque_extern(db) {
        return None;
    }
    let term = ConstTyId::new(db, ConstTyData::Abstract(expr, expected_ty));
    let (origin, owner) = match expr.data(db) {
        ConstExpr::Invocation(invocation) => {
            let owner = invocation.key.owner(db);
            (SemOrigin::Body(owner), Some(owner))
        }
        _ => (SemOrigin::Synthetic, None),
    };
    let (outcome, eval_obs) =
        force_const_term_value_with_observations(db, term, CtfeConfig::default(), origin);
    *observations = observations.union(db, eval_obs);
    match outcome {
        EvalOutcome::Ready(value) => Some(const_ty_from_sem_const(db, value.value())),
        EvalOutcome::Blocked(_) => None,
        EvalOutcome::Failed(failure) => Some(ConstTyId::invalid(
            db,
            owner.map_or(InvalidCause::Other, |owner| {
                invalid_cause_from_eval_failure(db, owner, failure)
            }),
        )),
    }
}

/// Evaluate a const type as far as its symbolic inputs permit, including
/// deferred expressions that retain a declaration's resolution context.
pub(crate) fn evaluate_type_level_const_ty<'db>(
    db: &'db dyn HirAnalysisDb,
    const_ty: ConstTyId<'db>,
    expected_ty: Option<TyId<'db>>,
) -> ConstTyId<'db> {
    // An implicit view describes access at the use site, not the const's value.
    let ty = const_ty.ty(db);
    let const_ty = const_ty.with_ty(db, ty.as_view(db).unwrap_or(ty));
    let expected_ty = expected_ty.map(|ty| ty.as_view(db).unwrap_or(ty));
    let evaluated = const_ty.evaluate(db, expected_ty);
    let ConstTyData::Abstract(expr, ty) = evaluated.data(db) else {
        return evaluated;
    };
    let concrete = if let Some(env) = const_canon_env(db, evaluated) {
        evaluate_type_level_const_expr(db, *expr, *ty, env)
    } else {
        evaluate_type_level_int_const_expr(db, *expr, *ty)
    };
    concrete.unwrap_or(evaluated)
}

fn const_ty_is_fully_ground<'db>(db: &'db dyn HirAnalysisDb, const_ty: ConstTyId<'db>) -> bool {
    match const_ty.data(db) {
        ConstTyData::TyVar(..) | ConstTyData::TyParam(..) => false,
        ConstTyData::Value(value) => sem_const_is_fully_ground(db, value.value()),
        ConstTyData::Description(value) => sem_const_is_fully_ground(db, *value),
        ConstTyData::Invalid(..) => false,
        ConstTyData::Computation { description, .. } => match description.repr() {
            ConstRepr::Value(value) => sem_const_is_fully_ground(db, value.value()),
            ConstRepr::Term(term) => const_ty_is_fully_ground(db, *term),
            ConstRepr::Deferred(_) => false,
        },
        ConstTyData::Abstract(expr, ty) => {
            ty_is_fully_ground(db, *ty) && const_expr_is_fully_ground(db, *expr)
        }
        ConstTyData::UnEvaluated { ty, capture, .. } => {
            ty.is_some_and(|ty| ty_is_fully_ground(db, ty))
                && match capture {
                    ConstCaptureEnv::Empty => true,
                    ConstCaptureEnv::Identity(_) => false,
                    ConstCaptureEnv::Bound(subst) => subst
                        .values()
                        .iter()
                        .copied()
                        .all(|arg| ty_is_fully_ground(db, arg)),
                }
        }
    }
}

pub fn concretize_const_ty_if_ground<'db>(
    db: &'db dyn HirAnalysisDb,
    const_ty: ConstTyId<'db>,
    env: ConstCanonEnv<'db>,
) -> Option<ConstTyId<'db>> {
    let mut obs = crate::analysis::semantic::access::trust::EvalObservations::EMPTY;
    concretize_const_ty_if_ground_with_observations(db, const_ty, env, &mut obs)
}

fn concretize_const_ty_if_ground_with_observations<'db>(
    db: &'db dyn HirAnalysisDb,
    const_ty: ConstTyId<'db>,
    env: ConstCanonEnv<'db>,
    observations: &mut crate::analysis::semantic::access::trust::EvalObservations<'db>,
) -> Option<ConstTyId<'db>> {
    if !const_ty_is_fully_ground(db, const_ty) {
        return None;
    }

    match const_ty.data(db) {
        ConstTyData::Value(..) | ConstTyData::Description(..) => Some(const_ty),
        ConstTyData::Computation { .. } => {
            let (evaluated, _, eval_obs) = evaluate_const_ty_in_context_with_observations(
                db,
                const_ty,
                Some(const_ty.ty(db)),
                None,
            );
            *observations = observations.union(db, eval_obs);
            Some(evaluated)
        }
        ConstTyData::UnEvaluated { ty, .. } => {
            let expected_ty = (*ty).unwrap_or_else(|| const_ty.ty(db));
            let (evaluated, _, eval_obs) = evaluate_const_ty_in_context_with_observations(
                db,
                const_ty,
                Some(expected_ty),
                None,
            );
            *observations = observations.union(db, eval_obs);
            if !const_ty_is_fully_ground(db, evaluated) {
                return None;
            }
            if let ConstTyData::Abstract(expr, expected_ty) = evaluated.data(db) {
                evaluate_type_level_const_expr_with_observations(
                    db,
                    *expr,
                    *expected_ty,
                    env,
                    observations,
                )
                .filter(|value| const_ty_is_fully_ground(db, *value))
                .or(Some(evaluated))
            } else {
                Some(evaluated)
            }
        }
        ConstTyData::Abstract(expr, expected_ty) => {
            evaluate_type_level_const_expr_with_observations(
                db,
                *expr,
                *expected_ty,
                env,
                observations,
            )
            .filter(|value| const_ty_is_fully_ground(db, *value))
        }
        ConstTyData::TyVar(..) | ConstTyData::TyParam(..) | ConstTyData::Invalid(..) => None,
    }
}

fn canonicalize_const_ty_for_display_with_observations<'db>(
    db: &'db dyn HirAnalysisDb,
    const_ty: ConstTyId<'db>,
    env: ConstCanonEnv<'db>,
    observations: &mut crate::analysis::semantic::access::trust::EvalObservations<'db>,
) -> Option<ConstTyId<'db>> {
    let ConstTyData::UnEvaluated { ty, .. } = const_ty.data(db) else {
        return None;
    };
    let expected_ty = (*ty).unwrap_or_else(|| const_ty.ty(db));
    let (evaluated, _, eval_obs) =
        evaluate_const_ty_in_context_with_observations(db, const_ty, Some(expected_ty), None);
    *observations = observations.union(db, eval_obs);
    if evaluated == const_ty || evaluated.ty(db).has_invalid(db) {
        return None;
    }
    Some(
        if let ConstTyData::Abstract(expr, expected_ty) = evaluated.data(db) {
            evaluate_type_level_const_expr_with_observations(
                db,
                *expr,
                *expected_ty,
                env,
                observations,
            )
            .unwrap_or(evaluated)
        } else {
            evaluated
        },
    )
}

pub fn complete_default_const_args_for_identity<'db>(
    db: &'db dyn HirAnalysisDb,
    ty: TyId<'db>,
) -> TyId<'db> {
    let mut observations = crate::analysis::semantic::access::trust::EvalObservations::EMPTY;
    complete_default_const_args_for_identity_with_observations(db, ty, &mut observations)
}

fn complete_default_const_args_for_identity_with_observations<'db>(
    db: &'db dyn HirAnalysisDb,
    ty: TyId<'db>,
    observations: &mut crate::analysis::semantic::access::trust::EvalObservations<'db>,
) -> TyId<'db> {
    let (base, args) = ty.decompose_ty_app(db);
    let TyData::TyBase(base_ty) = base.data(db) else {
        return ty;
    };
    let param_set = match base_ty {
        TyBase::Adt(adt) => collect_generic_params(db, adt.as_generic_param_owner(db)),
        TyBase::Func(func) => match *func {
            CallableDef::Func(def) => collect_generic_params(db, def.into()),
            CallableDef::VariantCtor(_) | CallableDef::StructCtor(_) => return ty,
        },
        _ => return ty,
    };
    let explicit_offset = param_set.offset_to_explicit_params_position(db);
    if args.len() <= explicit_offset {
        return ty;
    }
    let completed_args = match param_set.complete_args_with_observations(
        db,
        &args[..explicit_offset],
        &args[explicit_offset..],
        DefaultApplication::Identity,
        observations,
    ) {
        Ok(args) => args,
        Err(error) => return TyId::invalid(db, error.into_application_cause()),
    };
    if completed_args.len() == args.len().saturating_sub(explicit_offset) {
        return ty;
    }
    let mut full_args = args[..explicit_offset].to_vec();
    full_args.extend(completed_args);
    TyId::foldl_with_observations(db, base, &full_args, observations)
}

pub fn canonicalize_const_ty_for_mode<'db>(
    db: &'db dyn HirAnalysisDb,
    const_ty: ConstTyId<'db>,
    env: ConstCanonEnv<'db>,
    mode: ConstCanonMode,
) -> ConstTyId<'db> {
    canonicalize_const_ty_for_mode_with_observations(db, const_ty, env, mode).0
}

fn canonicalize_const_ty_for_mode_with_observations<'db>(
    db: &'db dyn HirAnalysisDb,
    const_ty: ConstTyId<'db>,
    env: ConstCanonEnv<'db>,
    mode: ConstCanonMode,
) -> (
    ConstTyId<'db>,
    crate::analysis::semantic::access::trust::EvalObservations<'db>,
) {
    let mut obs = crate::analysis::semantic::access::trust::EvalObservations::EMPTY;
    let const_ty = if env.assoc_evidence.is_some() {
        let folded = env.apply_assoc_evidence(db, TyId::const_ty(db, const_ty));
        let TyData::ConstTy(const_ty) = folded.data(db) else {
            return (const_ty, obs);
        };
        *const_ty
    } else {
        const_ty
    };
    let env = env.without_assoc_evidence();
    let mut canon_ty = |ty| {
        let (ty, ty_obs) = canonicalize_ty_for_mode_with_observations(db, ty, env, mode);
        obs = obs.union(db, ty_obs);
        ty
    };

    let canonicalized = match const_ty.data(db) {
        ConstTyData::TyVar(var, ty) => {
            ConstTyId::new(db, ConstTyData::TyVar(var.clone(), canon_ty(*ty)))
        }
        ConstTyData::TyParam(param, ty) => {
            ConstTyId::new(db, ConstTyData::TyParam(param.clone(), canon_ty(*ty)))
        }
        ConstTyData::Value(value) => const_ty_from_sem_const(
            db,
            canonicalize_sem_const_for_mode_with_observations(
                db,
                value.value(),
                env,
                mode,
                &mut obs,
            ),
        ),
        ConstTyData::Description(value) => const_ty_from_sem_const(
            db,
            canonicalize_sem_const_for_mode_with_observations(db, *value, env, mode, &mut obs),
        ),
        ConstTyData::Invalid(ty) => ConstTyId::new(db, ConstTyData::Invalid(canon_ty(*ty))),
        ConstTyData::Computation {
            description,
            source,
        } => {
            let mut folder = CanonicalizeInvocation::new(env, ConstCanonMode::Stored);
            let res = ConstTyId::new(
                db,
                ConstTyData::Computation {
                    description: Box::new(description.as_ref().clone().fold_with(db, &mut folder)),
                    source: source.fold_with(db, &mut folder),
                },
            );
            obs = obs.union(db, folder.observations);
            res
        }
        ConstTyData::Abstract(expr, ty) => {
            let expr =
                canonicalize_const_expr_for_mode_with_observations(db, *expr, env, mode, &mut obs);
            let (ty, ty_obs) = canonicalize_ty_for_mode_with_observations(db, *ty, env, mode);
            obs = obs.union(db, ty_obs);
            ConstTyId::new(db, ConstTyData::Abstract(expr, ty))
        }
        ConstTyData::UnEvaluated {
            body,
            ty,
            template_ty,
            const_def,
            capture,
            policy,
        } => ConstTyId::new(
            db,
            ConstTyData::UnEvaluated {
                body: *body,
                ty: ty.map(&mut canon_ty),
                template_ty: *template_ty,
                const_def: *const_def,
                capture: match capture {
                    ConstCaptureEnv::Bound(subst) => {
                        ConstCaptureEnv::from_subst(db, subst.map_values(&mut canon_ty))
                    }
                    ConstCaptureEnv::Empty | ConstCaptureEnv::Identity(_) => capture.clone(),
                },
                // The policy says when lowering checks the body, which a
                // comparison of the value it denotes must not see.
                policy: match mode {
                    ConstCanonMode::Identity => UnevaluatedConstPolicy::Evaluate,
                    ConstCanonMode::Stored | ConstCanonMode::Display => *policy,
                },
            },
        ),
    };

    if !matches!(mode, ConstCanonMode::Stored)
        && let ConstTyData::Computation { description, .. } = canonicalized.data(db)
    {
        let (evaluated, _, eval_obs) = evaluate_const_ty_in_context_with_observations(
            db,
            canonicalized,
            Some(description.ty()),
            None,
        );
        obs = obs.union(db, eval_obs);
        if evaluated != canonicalized {
            let (res, rec_obs) =
                canonicalize_const_ty_for_mode_with_observations(db, evaluated, env, mode);
            return (res, obs.union(db, rec_obs));
        }
        if let ConstRepr::Term(term) = description.repr() {
            let (res, rec_obs) =
                canonicalize_const_ty_for_mode_with_observations(db, *term, env, mode);
            return (res, obs.union(db, rec_obs));
        }
    }

    let result = match mode {
        ConstCanonMode::Stored => canonicalized,
        ConstCanonMode::Identity => {
            concretize_const_ty_if_ground_with_observations(db, canonicalized, env, &mut obs)
                .or_else(|| {
                    // A selected constant can reduce to an open parameter even
                    // when the whole expression is not ground. Reduce it before
                    // its enclosing invocation takes on a comparison identity.
                    // Stored terms keep their selection context for later forces.
                    let ty = match canonicalized.data(db) {
                        ConstTyData::UnEvaluated { ty: Some(ty), .. } => *ty,
                        ConstTyData::Abstract(expr, ty)
                            if matches!(
                                expr.data(db),
                                ConstExpr::TraitConst(_) | ConstExpr::InherentConst(_)
                            ) =>
                        {
                            *ty
                        }
                        _ => return None,
                    };
                    let (evaluated, _, eval_obs) = evaluate_const_ty_in_context_with_observations(
                        db,
                        canonicalized,
                        Some(ty),
                        None,
                    );
                    obs = obs.union(db, eval_obs);
                    if evaluated != canonicalized && evaluated.ty(db).invalid_cause(db).is_none() {
                        let (res, rec_obs) = canonicalize_const_ty_for_mode_with_observations(
                            db, evaluated, env, mode,
                        );
                        obs = obs.union(db, rec_obs);
                        Some(res)
                    } else {
                        None
                    }
                })
                .unwrap_or(canonicalized)
        }
        ConstCanonMode::Display => {
            concretize_const_ty_if_ground_with_observations(db, canonicalized, env, &mut obs)
                .or_else(|| {
                    canonicalize_const_ty_for_display_with_observations(
                        db,
                        canonicalized,
                        env,
                        &mut obs,
                    )
                })
                .unwrap_or(canonicalized)
        }
    };
    (result, obs)
}

fn canonicalize_sem_const_for_mode_with_observations<'db>(
    db: &'db dyn HirAnalysisDb,
    value: SemConstId<'db>,
    env: ConstCanonEnv<'db>,
    mode: ConstCanonMode,
    observations: &mut crate::analysis::semantic::access::trust::EvalObservations<'db>,
) -> SemConstId<'db> {
    if let &SemConstValue::Description(term) = value.value(db) {
        let (term, term_obs) =
            canonicalize_const_ty_for_mode_with_observations(db, term, env, mode);
        *observations = observations.union(db, term_obs);
        return sem_const_from_ty(db, TyId::const_ty(db, term))
            .unwrap_or_else(|| SemConstId::new(db, SemConstValue::Description(term)));
    }
    let mut canonicalize = |ty| {
        let (ty, ty_obs) = canonicalize_ty_for_mode_with_observations(db, ty, env, mode);
        *observations = observations.union(db, ty_obs);
        ty
    };
    let children = |children: &[SemConstId<'db>],
                    observations: &mut crate::analysis::semantic::access::trust::EvalObservations<'db>| {
        children
            .iter()
            .copied()
            .map(|child| {
                canonicalize_sem_const_for_mode_with_observations(
                    db,
                    child,
                    env,
                    mode,
                    observations,
                )
            })
            .collect::<Vec<_>>()
            .into_boxed_slice()
    };
    let value = match value.value(db) {
        SemConstValue::Unit => SemConstValue::Unit,
        SemConstValue::Type(ty) => SemConstValue::Type(ty.map(&mut canonicalize)),
        SemConstValue::Meta { ty, value } => SemConstValue::Meta {
            ty: canonicalize(*ty),
            value: value.clone(),
        },
        SemConstValue::Scalar { ty, value } => SemConstValue::Scalar {
            ty: canonicalize(*ty),
            value: value.clone(),
        },
        SemConstValue::Description(..) => unreachable!(),
        SemConstValue::Tuple { ty, elems } => SemConstValue::Tuple {
            ty: canonicalize(*ty),
            elems: children(elems, observations),
        },
        SemConstValue::Struct { ty, fields } => SemConstValue::Struct {
            ty: canonicalize(*ty),
            fields: children(fields, observations),
        },
        SemConstValue::Array { ty, elems } => SemConstValue::Array {
            ty: canonicalize(*ty),
            elems: children(elems, observations),
        },
        SemConstValue::Enum {
            ty,
            variant,
            fields,
        } => SemConstValue::Enum {
            ty: canonicalize(*ty),
            variant: *variant,
            fields: children(fields, observations),
        },
    };
    SemConstId::new(db, value)
}

pub fn canonicalize_ty_for_mode<'db>(
    db: &'db dyn HirAnalysisDb,
    ty: TyId<'db>,
    env: ConstCanonEnv<'db>,
    mode: ConstCanonMode,
) -> TyId<'db> {
    canonicalize_ty_for_mode_with_observations(db, ty, env, mode).0
}

fn canonicalize_ty_for_mode_with_observations<'db>(
    db: &'db dyn HirAnalysisDb,
    ty: TyId<'db>,
    env: ConstCanonEnv<'db>,
    mode: ConstCanonMode,
) -> (
    TyId<'db>,
    crate::analysis::semantic::access::trust::EvalObservations<'db>,
) {
    // A type is a DAG: `memo` canonicalizes each shared subtree once, where a
    // tree walk is exponential in the depth of a type like `(x, x)`.
    fn canonicalize_ty_impl<'db>(
        db: &'db dyn HirAnalysisDb,
        ty: TyId<'db>,
        env: ConstCanonEnv<'db>,
        mode: ConstCanonMode,
        finalize_self: bool,
        memo: &mut FxHashMap<
            (TyId<'db>, bool),
            (
                TyId<'db>,
                crate::analysis::semantic::access::trust::EvalObservations<'db>,
            ),
        >,
    ) -> (
        TyId<'db>,
        crate::analysis::semantic::access::trust::EvalObservations<'db>,
    ) {
        if let Some(&canonical) = memo.get(&(ty, finalize_self)) {
            return canonical;
        }
        let mut obs = crate::analysis::semantic::access::trust::EvalObservations::EMPTY;
        let mut canonical = match ty.data(db) {
            TyData::TyApp(abs, arg) => {
                let (abs, abs_obs) = canonicalize_ty_impl(db, *abs, env, mode, false, memo);
                let (arg, arg_obs) = canonicalize_ty_impl(db, *arg, env, mode, true, memo);
                obs = obs.union(db, abs_obs).union(db, arg_obs);
                match mode {
                    ConstCanonMode::Stored => TyId::app_structural(db, abs, arg),
                    ConstCanonMode::Identity | ConstCanonMode::Display => {
                        TyId::app_with_observations(db, abs, arg, &mut obs)
                    }
                }
            }
            TyData::ConstTy(const_ty) => {
                let (ct, ct_obs) =
                    canonicalize_const_ty_for_mode_with_observations(db, *const_ty, env, mode);
                obs = obs.union(db, ct_obs);
                TyId::const_ty(db, ct)
            }
            TyData::AssocTy(assoc) => {
                let (trait_inst, tr_obs) = canonicalize_trait_inst_for_mode_with_observations(
                    db,
                    assoc.trait_.as_predicate(db),
                    env,
                    mode,
                );
                obs = obs.union(db, tr_obs);
                let canonical = TyId::assoc_ty(db, trait_inst.trait_ref(db), assoc.name);
                match assoc.mode {
                    Some(shape_mode) => canonical.with_shape_mode(db, shape_mode),
                    None => canonical,
                }
            }
            TyData::QualifiedTy(trait_inst) => {
                let (trait_inst, tr_obs) =
                    canonicalize_trait_inst_for_mode_with_observations(db, *trait_inst, env, mode);
                obs = obs.union(db, tr_obs);
                TyId::qualified_ty(db, trait_inst)
            }
            TyData::TypeEval(eval) => {
                use super::ty_def::{TypeEvalArg, TypeEvalData, TypeEvalId};
                let kind = eval.kind(db).clone();
                let data = match eval.data(db) {
                    TypeEvalData::Call {
                        callee,
                        generic_args,
                        args,
                    } => TypeEvalData::Call {
                        callee: *callee,
                        generic_args: generic_args
                            .iter()
                            .map(|&arg| {
                                let (arg, arg_obs) =
                                    canonicalize_ty_impl(db, arg, env, mode, true, memo);
                                obs = obs.union(db, arg_obs);
                                arg
                            })
                            .collect(),
                        args: args
                            .iter()
                            .map(|arg| match arg {
                                TypeEvalArg::Type(t) => {
                                    let (t, t_obs) =
                                        canonicalize_ty_impl(db, *t, env, mode, true, memo);
                                    obs = obs.union(db, t_obs);
                                    TypeEvalArg::Type(t)
                                }
                                TypeEvalArg::Const(c) => {
                                    let (c, c_obs) =
                                        canonicalize_const_ty_for_mode_with_observations(
                                            db, *c, env, mode,
                                        );
                                    obs = obs.union(db, c_obs);
                                    TypeEvalArg::Const(c)
                                }
                            })
                            .collect(),
                    },
                    TypeEvalData::Expr { body, capture } => TypeEvalData::Expr {
                        body: *body,
                        capture: match capture {
                            ConstCaptureEnv::Bound(subst) => ConstCaptureEnv::from_subst(
                                db,
                                subst.map_values(|t| {
                                    let (t, t_obs) =
                                        canonicalize_ty_impl(db, t, env, mode, true, memo);
                                    obs = obs.union(db, t_obs);
                                    t
                                }),
                            ),
                            ConstCaptureEnv::Empty | ConstCaptureEnv::Identity(_) => {
                                capture.clone()
                            }
                        },
                    },
                };
                TyId::new(
                    db,
                    TyData::TypeEval(TypeEvalId::new(db, data, kind, eval.profile(db))),
                )
            }
            TyData::TyVar(_)
            | TyData::TyParam(_)
            | TyData::TyBase(_)
            | TyData::Never
            | TyData::Invalid(_) => ty,
        };

        if finalize_self && !matches!(mode, ConstCanonMode::Stored) {
            canonical =
                complete_default_const_args_for_identity_with_observations(db, canonical, &mut obs);
            let (norm, norm_obs) =
                normalize_ty_with_observations(db, canonical, env.scope, env.assumptions);
            canonical = norm;
            obs = obs.union(db, norm_obs);
        }
        memo.insert((ty, finalize_self), (canonical, obs));
        (canonical, obs)
    }

    // Associated-type evidence applies to the whole type, once.
    let ty = env.apply_assoc_evidence(db, ty);
    canonicalize_ty_impl(
        db,
        ty,
        env.without_assoc_evidence(),
        mode,
        true,
        &mut FxHashMap::default(),
    )
}

pub fn canonicalize_trait_inst_for_mode<'db>(
    db: &'db dyn HirAnalysisDb,
    trait_inst: TraitInstId<'db>,
    env: ConstCanonEnv<'db>,
    mode: ConstCanonMode,
) -> TraitInstId<'db> {
    canonicalize_trait_inst_for_mode_with_observations(db, trait_inst, env, mode).0
}

pub(crate) fn canonicalize_trait_inst_for_mode_with_observations<'db>(
    db: &'db dyn HirAnalysisDb,
    trait_inst: TraitInstId<'db>,
    env: ConstCanonEnv<'db>,
    mode: ConstCanonMode,
) -> (
    TraitInstId<'db>,
    crate::analysis::semantic::access::trust::EvalObservations<'db>,
) {
    let mut obs = crate::analysis::semantic::access::trust::EvalObservations::EMPTY;
    let trait_inst = env.apply_assoc_evidence(db, trait_inst);
    let env = env.without_assoc_evidence();
    let mut assoc_type_bindings: Vec<_> = trait_inst
        .assoc_type_bindings(db)
        .iter()
        .map(|(name, &ty)| {
            let (ty, ty_obs) = canonicalize_ty_for_mode_with_observations(db, ty, env, mode);
            obs = obs.union(db, ty_obs);
            (*name, ty)
        })
        .collect();
    assoc_type_bindings.sort_by(|(lhs, _), (rhs, _)| lhs.canonical_cmp(db, rhs));
    let args = trait_inst
        .args(db)
        .iter()
        .copied()
        .map(|ty| {
            let (ty, ty_obs) = canonicalize_ty_for_mode_with_observations(db, ty, env, mode);
            obs = obs.union(db, ty_obs);
            ty
        })
        .collect::<Vec<_>>();
    (
        TraitInstId::new(
            db,
            trait_inst.def(db),
            args,
            assoc_type_bindings.into_iter().collect::<IndexMap<_, _>>(),
            trait_inst.mode(db),
        ),
        obs,
    )
}

fn const_canon_env<'db>(
    db: &'db dyn HirAnalysisDb,
    const_ty: ConstTyId<'db>,
) -> Option<ConstCanonEnv<'db>> {
    match const_ty.data(db) {
        ConstTyData::Computation { source, .. } => Some(ConstCanonEnv::new(
            source.impl_env(db).normalization_scope(db),
            source.impl_env(db).assumptions(db),
            None,
        )),
        ConstTyData::UnEvaluated { body, .. } => Some(ConstCanonEnv::new(
            body.scope(),
            assumptions_for_body(db, *body),
            None,
        )),
        ConstTyData::Abstract(expr, _) => match expr.data(db) {
            ConstExpr::Invocation(invocation) => {
                let impl_env = invocation.key.impl_env(db);
                Some(ConstCanonEnv::new(
                    impl_env.normalization_scope(db),
                    impl_env.assumptions(db),
                    None,
                ))
            }
            ConstExpr::TraitConst(assoc) => Some(ConstCanonEnv::new(
                assoc.origin_scope(),
                assoc.assumptions(),
                None,
            )),
            ConstExpr::InherentConst(use_) => Some(ConstCanonEnv::new(
                use_.origin_scope(),
                use_.assumptions(),
                None,
            )),
            _ => None,
        },
        _ => None,
    }
}

pub(crate) fn normalize_const_tys_for_comparison<'db>(
    db: &'db dyn HirAnalysisDb,
    ty: TyId<'db>,
) -> TyId<'db> {
    normalize_const_tys_for_comparison_with_observations(db, ty).0
}

pub(crate) fn normalize_const_tys_for_comparison_with_observations<'db>(
    db: &'db dyn HirAnalysisDb,
    ty: TyId<'db>,
) -> (
    TyId<'db>,
    crate::analysis::semantic::access::trust::EvalObservations<'db>,
) {
    let mut obs = crate::analysis::semantic::access::trust::EvalObservations::EMPTY;
    let TyData::ConstTy(const_ty) = ty.data(db) else {
        return (ty, obs);
    };
    let canonicalized = const_canon_env(db, *const_ty).map_or(ty, |env| {
        let (canon, canon_obs) =
            canonicalize_ty_for_mode_with_observations(db, ty, env, ConstCanonMode::Identity);
        obs = obs.union(db, canon_obs);
        canon
    });
    let TyData::ConstTy(const_ty) = canonicalized.data(db) else {
        return (canonicalized, obs);
    };

    let compared = match const_ty.data(db) {
        ConstTyData::Abstract(expr, expected_ty)
            if !matches!(
                expr.data(db),
                ConstExpr::TraitConst(_) | ConstExpr::InherentConst(_) | ConstExpr::Invocation(_)
            ) =>
        {
            let (evaluated, eval_obs) =
                evaluate_type_level_int_const_expr_with_observations(db, *expr, *expected_ty);
            obs = obs.union(db, eval_obs);
            evaluated.map_or(canonicalized, |evaluated| TyId::const_ty(db, evaluated))
        }
        // A deferred body or a selected constant reduces as far as its
        // specialized inputs permit, as a type argument's does when applied.
        ConstTyData::UnEvaluated { ty: Some(_), .. }
        | ConstTyData::Abstract(..)
        | ConstTyData::Computation { .. } => {
            let (normalized, _, norm_obs) = evaluate_const_ty_in_context_with_observations(
                db,
                *const_ty,
                Some(const_ty.ty(db)),
                None,
            );
            obs = obs.union(db, norm_obs);
            if normalized.ty(db).has_pending(db) {
                return (normalized.ty(db), obs);
            }
            if normalized.ty(db).invalid_cause(db).is_none()
                && !matches!(normalized.data(db), ConstTyData::UnEvaluated { .. })
            {
                if let ConstTyData::Abstract(expr, expected_ty) = normalized.data(db) {
                    let (evaluated, eval_obs) =
                        evaluate_type_level_int_const_expr_with_observations(
                            db,
                            *expr,
                            *expected_ty,
                        );
                    obs = obs.union(db, eval_obs);
                    evaluated.map_or_else(
                        || TyId::const_ty(db, normalized),
                        |evaluated| TyId::const_ty(db, evaluated),
                    )
                } else {
                    TyId::const_ty(db, normalized)
                }
            } else {
                canonicalized
            }
        }
        _ => canonicalized,
    };
    (
        compared.fold_with(db, &mut RebaseConstUseEnv::Identity),
        obs,
    )
}

pub(crate) struct ValidatedUnEvaluatedConst<'db> {
    pub const_ty: ConstTyId<'db>,
    pub expected_ty: TyId<'db>,
    pub body_expected_ty: TyId<'db>,
}

/// Why type lowering rejects a constant whose body failed inference, or
/// `None` if inference succeeded. Only a type mismatch has a form at the
/// type. The body's owner, a named constant's declaration or an anonymous
/// constant's position, reports any other failure and a trait impl's
/// conformance check its mismatched constants, so their cause is `Other`,
/// which renders nothing; the parser reports a parse error.
pub(crate) fn const_body_failure<'db>(
    db: &'db dyn HirAnalysisDb,
    body: Body<'db>,
    diags: &[FuncBodyDiag<'db>],
    typed_body: &super::ty_check::TypedBody<'db>,
) -> Option<InvalidCause<'db>> {
    if typed_body.pending_dependency().is_some() || typed_body.result_ty().has_pending(db) {
        return Some(InvalidCause::PendingDependency(
            crate::analysis::ty::trait_resolution::PendingReason::Input,
            None,
        ));
    }
    if let Some((expected, given)) = diags.iter().find_map(|diag| match diag {
        FuncBodyDiag::Body(BodyDiag::TypeMismatch {
            expected, given, ..
        }) => Some((*expected, *given)),
        _ => None,
    }) {
        if let Some(ItemKind::ImplTrait(impl_trait)) = body.scope().parent_item(db)
            && impl_trait
                .assoc_consts(db)
                .any(|assoc_const| assoc_const.value_body(db) == Some(body))
        {
            return Some(InvalidCause::Other);
        }
        return Some(InvalidCause::ConstTyMismatch { expected, given });
    }
    if super::ty_check::diags_allow_evaluation(db, diags) {
        return None;
    }
    Some(match const_body_result_cause(db, body, typed_body) {
        InvalidCause::ParseError => InvalidCause::ParseError,
        _ => InvalidCause::Other,
    })
}

fn const_body_result_cause<'db>(
    db: &'db dyn HirAnalysisDb,
    body: Body<'db>,
    typed_body: &super::ty_check::TypedBody<'db>,
) -> InvalidCause<'db> {
    typed_body
        .body()
        .and_then(|body| typed_body.expr_ty(db, body.expr(db)).invalid_cause(db))
        .or_else(|| typed_body.result_ty().invalid_cause(db))
        .unwrap_or(InvalidCause::InvalidConstTyExpr { body })
}

pub(crate) fn validate_unevaluated_const_arg_with_observations<'db>(
    db: &'db dyn HirAnalysisDb,
    const_ty: ConstTyId<'db>,
    expected_ty: Option<TyId<'db>>,
    observations: &mut crate::analysis::semantic::access::trust::EvalObservations<'db>,
) -> Result<ValidatedUnEvaluatedConst<'db>, ArgumentFailure<'db>> {
    let ConstTyData::UnEvaluated {
        body,
        ty: const_ty_ty,
        template_ty,
        const_def,
        capture,
        ..
    } = const_ty.data(db)
    else {
        return Err(ArgumentFailure::Unavailable(InvalidCause::Other));
    };

    let Some(expected_ty) = expected_ty.or(*const_ty_ty) else {
        return Err(ArgumentFailure::Local(InvalidCause::InvalidConstTyExpr {
            body: *body,
        }));
    };
    let check_ty = template_ty.unwrap_or(expected_ty);
    let const_ty = const_ty.with_ty(db, expected_ty);

    // Type lowering reads a body's inference, never its checked result.
    // Checking discharges const requirements, which evaluates code that can
    // lower this same type, so reading it here would close a query cycle.
    // Requirements of a constant are reported by the constant's owner: a
    // named constant's declaration, or the position of an anonymous one
    // (`check_declared_type_requirements`, `check_body_requirements`).
    let owner = match const_def {
        Some(const_def) => BodyOwner::Const(*const_def),
        None => BodyOwner::AnonConstBody {
            body: *body,
            expected: check_ty,
        },
    };
    let (diags, typed_body) = infer_body(db, owner);
    *observations = observations.union(db, typed_body.observations());
    if let Some(cause) = const_body_failure(db, *body, diags, typed_body) {
        if matches!(cause, InvalidCause::Other) {
            return Err(ArgumentFailure::Unavailable(InvalidCause::Other));
        }
        if const_def.is_none() {
            return Err(ArgumentFailure::Local(cause));
        }
        return Err(ArgumentFailure::Forwarded(cause));
    }
    // A named constant's checked body also rejects an invalid declared type.
    if const_def.is_some_and(|const_def| const_def.ty(db).has_invalid(db)) {
        return Err(ArgumentFailure::Forwarded(const_body_result_cause(
            db, *body, typed_body,
        )));
    }
    if let Some(cause) = const_body_language_failure(
        db,
        *body,
        typed_body,
        super::const_check::body_supports_const_closures(db, *body),
    ) {
        return Err(if const_def.is_some() {
            ArgumentFailure::Forwarded(cause)
        } else {
            ArgumentFailure::Local(cause)
        });
    }

    if const_def.is_some() {
        let owner = BodyOwner::AnonConstBody {
            body: *body,
            expected: check_ty,
        };
        let profile = super::const_check::requested_eval_profile_for_owner(db, owner);
        let report =
            eval_body_owner_const_with_evidence(db, owner, capture.generic_subst(db), profile);
        *observations = observations.union(db, report.evidence.observations);
        if let EvalOutcome::Failed(failure) = report.outcome {
            return Err(ArgumentFailure::Forwarded(invalid_cause_from_eval_failure(
                db, owner, failure,
            )));
        }
    }

    let specialized_check_ty = if template_ty.is_some() {
        capture.specialize(db, check_ty)
    } else {
        expected_ty
    };
    // A selected default's declared type can be a projection (`Self::X`)
    // that only normalizes once its implementation is known.
    let [specialized_check_ty, expected_check_ty] = [specialized_check_ty, expected_ty].map(|ty| {
        let (ty, norm_obs) =
            normalize_ty_with_observations(db, ty, body.scope(), PredicateListId::empty_list(db));
        *observations = observations.union(db, norm_obs);
        ty
    });
    check_const_argument_type_with_observations(
        db,
        specialized_check_ty,
        Some(expected_check_ty),
        observations,
    )?;
    Ok(ValidatedUnEvaluatedConst {
        const_ty,
        expected_ty,
        body_expected_ty: check_ty,
    })
}

#[salsa::interned]
#[derive(Debug)]
pub struct ConstTyId<'db> {
    pub data: ConstTyData<'db>,
}

fn u256_modulus() -> BigUint {
    BigUint::one() << 256usize
}

fn bigint_to_u256_word(value: &BigInt) -> Option<BigUint> {
    let modulus = u256_modulus();
    match value.sign() {
        Sign::Minus => {
            let abs = value.magnitude();
            if abs > &modulus {
                return None;
            }
            if abs.is_zero() {
                Some(BigUint::zero())
            } else {
                Some(&modulus - abs)
            }
        }
        _ => value
            .to_biguint()
            .and_then(|value| (value < modulus).then_some(value)),
    }
}

/// A fault names the expression that raised it, so the diagnostic points where
/// full CTFE of the same body would.
#[derive(Clone, Debug)]
enum ConstIntError<'db> {
    Overflow(ExprId),
    DivisionByZero(ExprId),
    NegativeExponent(ExprId),
    /// A literal, as written, does not fit its expected type on every
    /// target.
    LiteralOutOfRange {
        expr: ExprId,
        literal: String,
        ty: TyId<'db>,
    },
    /// The expression is not a pure integer expression. Callers may fall
    /// through to full CTFE rather than reporting an arithmetic error.
    NotIntExpr,
}

fn const_int_error<'db>(fault: PrimitiveFault, expr: ExprId) -> ConstIntError<'db> {
    match fault {
        PrimitiveFault::ArithmeticOverflow => ConstIntError::Overflow(expr),
        PrimitiveFault::DivisionByZero => ConstIntError::DivisionByZero(expr),
        PrimitiveFault::NegativeExponent => ConstIntError::NegativeExponent(expr),
        PrimitiveFault::OutsideSupportedSubset
        | PrimitiveFault::InvalidCast
        | PrimitiveFault::UnsupportedCast => ConstIntError::NotIntExpr,
    }
}

fn invalid_cause_from_const_int_error<'db>(
    body: Body<'db>,
    err: ConstIntError<'db>,
) -> Option<InvalidCause<'db>> {
    match err {
        ConstIntError::Overflow(expr) => {
            Some(InvalidCause::ConstEvalArithmeticOverflow { body, expr })
        }
        ConstIntError::DivisionByZero(expr) => {
            Some(InvalidCause::ConstEvalDivisionByZero { body, expr })
        }
        ConstIntError::NegativeExponent(expr) => {
            Some(InvalidCause::ConstEvalNegativeExponent { body, expr })
        }
        ConstIntError::LiteralOutOfRange { expr, literal, ty } => {
            Some(InvalidCause::IntLiteralOutOfRange {
                body,
                expr,
                literal,
                ty,
            })
        }
        ConstIntError::NotIntExpr => None,
    }
}

/// The value of an integer expression of literals, constants and arithmetic,
/// before type checking, in the arithmetic mode of the body's scope.
fn eval_int_expr<'db>(
    db: &'db dyn HirAnalysisDb,
    body: Body<'db>,
    expr: ExprId,
    expected: Option<TyId<'db>>,
    has_captures: &dyn Fn() -> bool,
) -> Result<BigInt, ConstIntError<'db>> {
    let Partial::Present(data) = expr.data(db, body) else {
        return Err(ConstIntError::NotIntExpr);
    };
    match data {
        Expr::Block(stmts, crate::hir_def::BlockKind::Normal) => {
            let [stmt] = stmts.as_slice() else {
                return Err(ConstIntError::NotIntExpr);
            };
            let Partial::Present(Stmt::Expr(inner)) = stmt.data(db, body) else {
                return Err(ConstIntError::NotIntExpr);
            };
            eval_int_expr(db, body, *inner, expected, has_captures)
        }
        Expr::Lit(LitKind::Int(value)) => int_literal_value(db, expr, *value, expected, false),
        Expr::Un(inner, op) => {
            let Partial::Present(inner_data) = inner.data(db, body) else {
                return Err(ConstIntError::Overflow(expr));
            };
            // A negated literal is checked as negative: `-128` fits `i8`.
            let value = match (op, inner_data) {
                (UnOp::Minus, Expr::Lit(LitKind::Int(value))) => {
                    int_literal_value(db, expr, *value, expected, true)?
                }
                _ => eval_int_expr(db, body, *inner, expected, has_captures)?,
            };
            match op {
                UnOp::Plus => Ok(value),
                UnOp::Minus => {
                    let Some(expected) = expected else {
                        return Err(ConstIntError::Overflow(expr));
                    };
                    let op = UnaryOp::Neg(body.scope().arithmetic_mode(db).into());
                    let value = execute_source_int_unary(db, expected, op, value)
                        .map_err(|fault| const_int_error(fault, expr))?;
                    wrap_int(db, expected, value)
                }
                _ => Err(ConstIntError::NotIntExpr),
            }
        }
        Expr::Bin(lhs, rhs, op) => {
            let (Partial::Present(_), Partial::Present(_)) =
                (lhs.data(db, body), rhs.data(db, body))
            else {
                return Err(ConstIntError::Overflow(expr));
            };
            let expected = expected.unwrap_or_else(|| TyId::u256(db));
            let lhs = eval_int_expr(db, body, *lhs, Some(expected), has_captures)?;
            let rhs = eval_int_expr(db, body, *rhs, Some(expected), has_captures)?;
            let op = BinaryOp::new(*op, body.scope().arithmetic_mode(db).into())
                .ok_or(ConstIntError::NotIntExpr)?;
            let value = execute_source_int_binary(db, expected, op, lhs, rhs)
                .map_err(|fault| const_int_error(fault, expr))?;
            wrap_int(db, expected, value)
        }
        // A path's meaning under captured generic arguments needs full CTFE.
        Expr::Path(path) => {
            if has_captures() {
                return Err(ConstIntError::NotIntExpr);
            }
            let Some(path) = path.to_opt() else {
                return Err(ConstIntError::NotIntExpr);
            };
            let assumptions = assumptions_for_body(db, body);
            let resolved = resolve_path(db, path, body.scope(), assumptions, true)
                .map_err(|_| ConstIntError::NotIntExpr)?;
            let const_ty = match resolved {
                PathRes::Const(const_def, declared_ty) => {
                    let body = const_def
                        .body(db)
                        .to_opt()
                        .ok_or(ConstIntError::NotIntExpr)?;
                    ConstTyId::from_body(db, body, Some(declared_ty), Some(const_def))
                }
                PathRes::TraitConst(_, inst, name) => {
                    let solve_cx =
                        TraitSolveCx::new(db, body.scope()).with_assumptions(assumptions);
                    const_ty_from_trait_const(db, solve_cx, inst, name)
                        .ok_or(ConstIntError::NotIntExpr)?
                }
                PathRes::InherentConst(recv_ty, impl_, name) => const_ty_from_inherent_const(
                    db,
                    TraitSolveCx::new(db, body.scope()).with_assumptions(assumptions),
                    impl_,
                    recv_ty,
                    name,
                )
                .ok_or(ConstIntError::NotIntExpr)?,
                _ => return Err(ConstIntError::NotIntExpr),
            };
            let Some(value) = const_ty.evaluate(db, None).integer_value(db) else {
                return Err(ConstIntError::NotIntExpr);
            };
            wrap_int(db, expected.unwrap_or_else(|| TyId::u256(db)), value)
        }
        _ => Err(ConstIntError::NotIntExpr),
    }
}

/// The magnitude of the literal `int`, which must fit the `expected` integer
/// type, negated by `expr` or not, on every target.
fn int_literal_value<'db>(
    db: &'db dyn HirAnalysisDb,
    expr: ExprId,
    int: IntegerId<'db>,
    expected: Option<TyId<'db>>,
    negated: bool,
) -> Result<BigInt, ConstIntError<'db>> {
    let value = int.data(db);
    if let Some(ty) = expected
        && let Some(prim) = ty.as_prim(db)
        && prim.is_integral()
        && !int_literal_fits_prim(db.compilation_settings().target(db), prim, value, negated)
    {
        let sign = if negated { "-" } else { "" };
        return Err(ConstIntError::LiteralOutOfRange {
            expr,
            literal: format!("{sign}{value}"),
            ty,
        });
    }
    Ok(BigInt::from(value.clone()))
}

/// `value` reduced to the range of `ty`, as a wrapping operation's result is.
fn wrap_int<'db>(
    db: &dyn HirAnalysisDb,
    ty: TyId<'db>,
    value: BigInt,
) -> Result<BigInt, ConstIntError<'db>> {
    let (bits, signed) = int_ty_shape(db, ty).ok_or(ConstIntError::NotIntExpr)?;
    Ok(normalize_int_to_shape(value, bits, signed))
}

pub(super) fn try_eval_const_int_expr<'db>(
    db: &'db dyn HirAnalysisDb,
    body: Body<'db>,
    expr: ExprId,
    expected_ty: TyId<'db>,
) -> Option<BigInt> {
    eval_int_expr(
        db,
        body,
        expr,
        int_ty_shape(db, expected_ty).map(|_| expected_ty),
        &|| false,
    )
    .ok()
}

pub(crate) fn evaluate_const_ty<'db>(
    db: &'db dyn HirAnalysisDb,
    const_ty: ConstTyId<'db>,
    expected_ty: Option<TyId<'db>>,
) -> (ConstTyId<'db>, ArgumentFailureOrigin) {
    evaluate_const_ty_in_context(db, const_ty, expected_ty, None)
}

// Keep trait assumptions and the scope that supplies boolean premises together
// in the query key. Ordinary const evaluation uses the body's own scope.
type CallerContext<'db> = (ScopeId<'db>, PredicateListId<'db>);

pub(super) fn evaluate_const_ty_in_context<'db>(
    db: &'db dyn HirAnalysisDb,
    const_ty: ConstTyId<'db>,
    expected_ty: Option<TyId<'db>>,
    caller: Option<CallerContext<'db>>,
) -> (ConstTyId<'db>, ArgumentFailureOrigin) {
    let (evaluated, origin, _) =
        evaluate_const_ty_in_context_with_observations(db, const_ty, expected_ty, caller);
    (evaluated, origin)
}

pub(crate) fn evaluate_const_ty_in_context_with_observations<'db>(
    db: &'db dyn HirAnalysisDb,
    const_ty: ConstTyId<'db>,
    expected_ty: Option<TyId<'db>>,
    caller: Option<CallerContext<'db>>,
) -> (
    ConstTyId<'db>,
    ArgumentFailureOrigin,
    crate::analysis::semantic::access::trust::EvalObservations<'db>,
) {
    let caller_policy = match const_ty.data(db) {
        ConstTyData::UnEvaluated { policy, .. } => Some(*policy),
        _ => None,
    };
    let (key_const_ty, key_expected_ty) = match const_ty.data(db) {
        ConstTyData::UnEvaluated {
            body,
            ty,
            template_ty,
            const_def,
            capture,
            policy,
        } => {
            let normalized = if *policy == UnevaluatedConstPolicy::Evaluate {
                const_ty
            } else {
                ConstTyId::new(
                    db,
                    ConstTyData::UnEvaluated {
                        body: *body,
                        ty: *ty,
                        template_ty: *template_ty,
                        const_def: *const_def,
                        capture: capture.clone(),
                        policy: UnevaluatedConstPolicy::Evaluate,
                    },
                )
            };
            (normalized, expected_ty.or(*ty))
        }
        _ => (const_ty, expected_ty),
    };
    let (evaluated, origin, observations) =
        evaluate_const_ty_tracked(db, key_const_ty, key_expected_ty, caller);
    if evaluated == key_const_ty {
        (const_ty, origin, observations)
    } else if let Some(policy) = caller_policy
        && let ConstTyData::UnEvaluated {
            body,
            ty,
            template_ty,
            const_def,
            capture,
            policy: eval_policy,
        } = evaluated.data(db)
        && *eval_policy != policy
    {
        let restored = ConstTyId::new(
            db,
            ConstTyData::UnEvaluated {
                body: *body,
                ty: *ty,
                template_ty: *template_ty,
                const_def: *const_def,
                capture: capture.clone(),
                policy,
            },
        );
        (restored, origin, observations)
    } else {
        (evaluated, origin, observations)
    }
}

#[salsa::tracked(
    returns(copy),
    cycle_initial = evaluate_const_ty_cycle_initial,
    cycle_fn = evaluate_const_ty_cycle_fn
)]
fn evaluate_const_ty_tracked<'db>(
    db: &'db dyn HirAnalysisDb,
    const_ty: ConstTyId<'db>,
    expected_ty: Option<TyId<'db>>,
    caller: Option<CallerContext<'db>>,
) -> (
    ConstTyId<'db>,
    ArgumentFailureOrigin,
    crate::analysis::semantic::access::trust::EvalObservations<'db>,
) {
    let mut origin = ArgumentFailureOrigin::Application;
    let mut observations = crate::analysis::semantic::access::trust::EvalObservations::EMPTY;
    let evaluated = evaluate_const_ty_impl(
        db,
        const_ty,
        expected_ty,
        caller,
        &mut origin,
        &mut observations,
    );
    (evaluated, origin, observations)
}

fn evaluate_const_ty_impl<'db>(
    db: &'db dyn HirAnalysisDb,
    const_ty: ConstTyId<'db>,
    expected_ty: Option<TyId<'db>>,
    caller: Option<CallerContext<'db>>,
    origin: &mut ArgumentFailureOrigin,
    observations: &mut crate::analysis::semantic::access::trust::EvalObservations<'db>,
) -> ConstTyId<'db> {
    let evaluate =
        |value,
         expected,
         origin: &mut _,
         observations: &mut crate::analysis::semantic::access::trust::EvalObservations<'db>| {
            let (value, source, obs) =
                evaluate_const_ty_in_context_with_observations(db, value, expected, caller);
            *origin = source;
            *observations = observations.union(db, obs);
            value
        };
    let assumptions = caller.map_or_else(|| PredicateListId::empty_list(db), |(_, preds)| preds);
    if let ConstTyData::Computation {
        description,
        source,
    } = const_ty.data(db)
    {
        if let ConstRepr::Term(term) = description.repr()
            && let ConstTyData::Abstract(expr, _) = term.data(db)
            && expr.is_opaque_extern(db)
        {
            return const_ty;
        }
        let (outcome, obs) = force_const_description_with_observations(
            db,
            description,
            CtfeConfig::default(),
            SemOrigin::Body(source.owner(db)),
        );
        *observations = observations.union(db, obs);
        return match outcome {
            EvalOutcome::Ready(value) => evaluate(
                const_ty_from_sem_const(db, value.value()),
                expected_ty,
                origin,
                observations,
            ),
            EvalOutcome::Blocked(_) => const_ty,
            EvalOutcome::Failed(failure) => ConstTyId::invalid(
                db,
                invalid_cause_from_eval_failure(db, source.owner(db), failure),
            ),
        };
    }

    if let ConstTyData::Abstract(expr, _) = const_ty.data(db)
        && !expr.is_opaque_extern(db)
        && !matches!(
            expr.data(db),
            ConstExpr::TraitConst(_) | ConstExpr::InherentConst(_)
        )
    {
        let (outcome, obs) = force_const_term_value_with_observations(
            db,
            const_ty,
            CtfeConfig::default(),
            SemOrigin::Synthetic,
        );
        *observations = observations.union(db, obs);
        match outcome {
            EvalOutcome::Ready(value) => {
                return evaluate(
                    const_ty_from_sem_const(db, value.value()),
                    expected_ty,
                    origin,
                    observations,
                );
            }
            EvalOutcome::Blocked(_) => {}
            EvalOutcome::Failed(failure) => {
                let cause = if let ConstExpr::Invocation(invocation) = expr.data(db) {
                    invalid_cause_from_eval_failure(db, invocation.key.owner(db), failure)
                } else {
                    InvalidCause::Other
                };
                return ConstTyId::invalid(db, cause);
            }
        }
    }

    if let ConstTyData::Abstract(expr, ty) = const_ty.data(db)
        && let ConstExpr::InherentConst(use_) = expr.data(db)
        && let Some(resolved) =
            const_ty_from_inherent_const_use_with_observations(db, *use_, observations)
    {
        let evaluated = evaluate(resolved, expected_ty.or(Some(*ty)), origin, observations);
        if evaluated.ty(db).has_invalid(db) || !selected_const_requires_original_use(db, evaluated)
        {
            return evaluated;
        }
    }

    if let ConstTyData::Abstract(expr, ty) = const_ty.data(db)
        && let ConstExpr::TraitConst(assoc) = expr.data(db)
    {
        if let Some(resolved) =
            const_ty_from_assoc_const_use_with_observations(db, *assoc, observations)
        {
            let evaluated = evaluate(resolved, expected_ty.or(Some(*ty)), origin, observations);
            if evaluated.ty(db).has_invalid(db) {
                return evaluated;
            }
            if selected_const_requires_original_use(db, evaluated) {
                return const_ty;
            }
            return evaluated;
        }
        // Unresolvable here (e.g. `Self` is still generic): keep the const
        // abstract, but adopt the use position's integer shape the same way
        // resolved trait consts are normalized into it on evaluation.
        if let Some(expected) = expected_ty
            && expected != *ty
            && int_ty_shape(db, expected).is_some()
            && int_ty_shape(db, *ty).is_some()
        {
            return const_ty.with_ty(db, expected);
        }
        return const_ty;
    }

    let (body, const_ty_ty, template_ty, capture, const_def) = if let ConstTyData::UnEvaluated {
        body,
        ty,
        template_ty,
        capture,
        const_def,
        ..
    } = const_ty.data(db)
    {
        (*body, *ty, *template_ty, capture.clone(), *const_def)
    } else {
        let const_ty_ty = const_ty.ty(db);
        return match check_const_argument_type_with_observations(
            db,
            const_ty_ty,
            expected_ty,
            observations,
        ) {
            Ok(_) => const_ty,
            Err(failure) => {
                *origin = failure.origin();
                let ty = TyId::invalid(db, failure.into_cause());
                return const_ty.swap_ty(db, ty);
            }
        };
    };

    let expected_ty = expected_ty.or(const_ty_ty);
    let check_ty = template_ty.or(expected_ty);
    // Materializing an identity capture reads the owner's parameter schema,
    // which can depend on this very body (a const argument in a parameter
    // type). Only materialize it where the body can observe the capture.
    let capture_cell = OnceCell::new();
    let capture_subst = || capture_cell.get_or_init(|| capture.complete(db)).as_ref();
    // Whether the body can observe a capture does not depend on the formals
    // being settled: asking `complete` would read them.
    let has_captures = || match &capture {
        ConstCaptureEnv::Empty => false,
        ConstCaptureEnv::Identity(domain) => domain.has_formals(db),
        ConstCaptureEnv::Bound(subst) => !subst.values().is_empty(),
    };

    let Partial::Present(expr) = body.expr(db).data(db, body) else {
        return ConstTyId::invalid(db, InvalidCause::ParseError);
    };

    let expr = expr.clone();

    if let Expr::Path(path) = &expr {
        let Some(path) = path.to_opt() else {
            return ConstTyId::invalid(db, InvalidCause::ParseError);
        };

        let (assumptions, assumption_obs) = assumptions_for_body_with_observations(db, body);
        *observations = observations.union(db, assumption_obs);
        // Eager lowering records an associated const use in the scope its
        // type is lowered in, the item around this body; record it the same
        // way so both lowerings name one constant. Both solve alike there.
        let mut use_item = body.scope().parent_item(db);
        while let Some(ItemKind::Body(parent)) = use_item {
            use_item = parent.scope().parent_item(db);
        }
        let use_scope = use_item.map_or(body.scope(), ScopeId::Item);
        let lowering_cx = LoweringContext::new();
        let resolution =
            resolve_path_with_minter(db, path, body.scope(), assumptions, true, &lowering_cx);
        *observations = observations.union(db, lowering_cx.observations());
        if let Err(err) = &resolution {
            use super::trait_resolution::PendingReason;
            use crate::analysis::name_resolution::path_resolver::PathResErrorKind;
            let dependency = match err.kind {
                PathResErrorKind::PendingDependency(module) => {
                    Some((PendingReason::GeneratedModule, Some(module)))
                }
                PathResErrorKind::PendingMember(reason) => Some((reason, None)),
                _ => None,
            };
            if let Some((reason, module)) = dependency {
                return ConstTyId::invalid(db, InvalidCause::PendingDependency(reason, module));
            }
        }
        if let Ok(resolved_path) = resolution {
            match resolved_path {
                PathRes::Ty(ty) | PathRes::TyAlias(_, ty, _) => {
                    if let TyData::ConstTy(const_ty) = ty.data(db) {
                        if let ConstTyData::TyParam(..) = const_ty.data(db)
                            && let Some(arg) = capture_subst().and_then(|subst| {
                                let key = subst.domain().schema(db).original_key(db, ty)?;
                                subst.get(db, key)
                            })
                            && let TyData::ConstTy(arg_const) = arg.data(db)
                        {
                            let expected = expected_ty.or(Some(arg_const.ty(db)));
                            return evaluate(*arg_const, expected, origin, observations);
                        }
                        return evaluate(*const_ty, expected_ty, origin, observations);
                    }
                }
                PathRes::Const(const_def, ty) => {
                    if let Some(body) = const_def.body(db).to_opt() {
                        let const_ty = ConstTyId::from_body(db, body, Some(ty), Some(const_def));
                        let expected = expected_ty.or(Some(ty));
                        return evaluate(const_ty, expected, origin, observations);
                    }
                }
                PathRes::TraitConst(recv_ty, inst, name) => {
                    let mut args = inst.args(db).clone();
                    if let Some(self_arg) = args.first_mut() {
                        *self_arg = recv_ty;
                    }
                    let inst = TraitInstId::new(
                        db,
                        inst.def(db),
                        args,
                        inst.assoc_type_bindings(db).clone(),
                        inst.mode(db),
                    );
                    let inst = capture.specialize(db, inst);
                    let (assumptions, spec_obs) =
                        capture.specialize_assumptions_with_observations(db, assumptions);
                    *observations = observations.union(db, spec_obs);

                    let mk_abstract = |expected_ty: TyId<'db>| {
                        let expr = ConstExprId::new(
                            db,
                            ConstExpr::TraitConst(AssocConstUse::new(
                                use_scope,
                                assumptions,
                                inst,
                                name,
                            )),
                        );
                        ConstTyId::new(db, ConstTyData::Abstract(expr, expected_ty))
                    };

                    let solve_cx = TraitSolveCx::new(db, use_scope).with_assumptions(assumptions);
                    if let Some(const_ty) = const_ty_from_trait_const_with_observations(
                        db,
                        solve_cx,
                        inst,
                        name,
                        observations,
                    ) {
                        let evaluated = evaluate(const_ty, expected_ty, origin, observations);
                        if evaluated.ty(db).has_invalid(db) {
                            return evaluated;
                        }
                        if selected_const_requires_original_use(db, evaluated) {
                            return mk_abstract(expected_ty.unwrap_or_else(|| const_ty.ty(db)));
                        }
                        return evaluated;
                    }

                    if let Some(expected_ty) = expected_ty {
                        return mk_abstract(expected_ty);
                    }
                }
                PathRes::InherentConst(recv_ty, impl_, name) => {
                    let recv_ty = capture.specialize(db, recv_ty);
                    let (assumptions, spec_obs) =
                        capture.specialize_assumptions_with_observations(db, assumptions);
                    *observations = observations.union(db, spec_obs);
                    let mk_abstract = |expected_ty: TyId<'db>| {
                        let use_ = super::assoc_const::InherentConstUse::new(
                            use_scope,
                            assumptions,
                            impl_,
                            recv_ty,
                            name,
                        );
                        let expr = ConstExprId::new(db, ConstExpr::InherentConst(use_));
                        ConstTyId::new(db, ConstTyData::Abstract(expr, expected_ty))
                    };

                    if let Some(const_ty) = const_ty_from_inherent_const_with_observations(
                        db,
                        TraitSolveCx::new(db, use_scope).with_assumptions(assumptions),
                        impl_,
                        recv_ty,
                        name,
                        observations,
                    ) {
                        let evaluated = evaluate(const_ty, expected_ty, origin, observations);
                        if evaluated.ty(db).has_invalid(db) {
                            return evaluated;
                        }
                        if selected_const_requires_original_use(db, evaluated) {
                            return mk_abstract(expected_ty.unwrap_or_else(|| const_ty.ty(db)));
                        }
                        return evaluated;
                    }

                    if let Some(expected_ty) = expected_ty {
                        return mk_abstract(expected_ty);
                    }
                }
                PathRes::EnumVariant(variant) if variant.ty.is_unit_variant_only_enum(db) => {
                    let const_ty = const_ty_from_sem_const(
                        db,
                        enum_const(
                            db,
                            variant.ty,
                            VariantIndex(variant.variant.idx),
                            Box::new([]),
                        ),
                    );
                    return evaluate(const_ty, expected_ty, origin, observations);
                }
                _ => {}
            }
        }

        // If the path failed to resolve but looks like a path to a value
        // (e.g., a trait associated const like `Type::CONST`), keep it
        // unevaluated and assume the expected type if available, avoiding
        // spurious diagnostics here. Downstream checks will validate usage.
        if path.parent(db).is_some() {
            return expected_ty.map_or(const_ty, |expected_ty| const_ty.with_ty(db, expected_ty));
        }

        return ConstTyId::invalid(db, InvalidCause::InvalidConstTyExpr { body });
    }

    // Try BigInt-based evaluation for integer arithmetic expressions (checked arithmetic).
    if matches!(
        expr,
        Expr::Block(..) | Expr::Un(..) | Expr::Bin(..) | Expr::Lit(LitKind::Int(..))
    ) {
        let expected_int_ty = expected_ty.filter(|ty| int_ty_shape(db, *ty).is_some());
        match eval_int_expr(db, body, body.expr(db), expected_int_ty, &has_captures) {
            Ok(value) => {
                if let Some(word) = bigint_to_u256_word(&value) {
                    let mut table = UnificationTable::new(db);
                    let ty = table.new_var(TyVarSort::Integral, &Kind::Star);
                    return match check_const_ty(db, ty, expected_ty, &mut table) {
                        Ok(ty) => {
                            const_ty_from_sem_const(db, int_const(db, ty, BigInt::from(word)))
                        }
                        Err(err) => ConstTyId::invalid(db, err),
                    };
                }
            }
            // An expression BigInt evaluation cannot handle, such as a call,
            // falls through to CTFE.
            Err(err) => {
                if let Some(cause) = invalid_cause_from_const_int_error(body, err) {
                    return ConstTyId::invalid(db, cause);
                }
            }
        }
    }

    if check_ty.is_none() {
        return ConstTyId::invalid(db, InvalidCause::InvalidConstTyExpr { body });
    }
    let validated = match validate_unevaluated_const_arg_with_observations(
        db,
        const_ty,
        expected_ty,
        observations,
    ) {
        Ok(validated) => validated,
        Err(failure) => {
            *origin = failure.origin();
            let cause = match failure.into_cause() {
                InvalidCause::InvalidConstTyExpr { body } => InvalidCause::ConstEvalUnsupported {
                    body,
                    expr: body.expr(db),
                },
                cause => cause,
            };
            return ConstTyId::invalid(db, cause);
        }
    };

    let owner = super::ty_check::BodyOwner::AnonConstBody {
        body,
        expected: validated.body_expected_ty,
    };
    let key = SemanticInstanceKey::of(
        db,
        owner,
        capture.generic_subst(db),
        EffectProviderSubst::empty(db),
        ImplEnv::new(
            db,
            caller.map_or_else(|| owner.scope(), |(scope, _)| scope),
            assumptions,
            vec![],
        ),
        EvidenceList::none(db),
    );
    let request = const_computation_for_instance(db, key, Vec::new());
    let config = CtfeConfig {
        profile: super::const_check::requested_eval_profile_for_body(db, body),
        ..CtfeConfig::default()
    };
    let (described, obs) =
        super::super::semantic::ctfe::describe_const_computation_with_observations(
            db, request, config,
        );
    *observations = observations.union(db, obs);
    let evaluated = match described {
        EvalOutcome::Ready(description) => match description.repr() {
            ConstRepr::Value(value) => const_ty_from_sem_const(db, value.value()),
            ConstRepr::Term(_) => ConstTyId::new(
                db,
                ConstTyData::Computation {
                    description: Box::new(description),
                    source: key,
                },
            ),
            ConstRepr::Deferred(_) => validated.const_ty,
        },
        EvalOutcome::Blocked(_) => validated.const_ty,
        EvalOutcome::Failed(failure) => {
            let cause = invalid_cause_from_eval_failure(db, owner, failure);
            if const_def.is_some() && !matches!(cause, InvalidCause::PendingDependency(..)) {
                return ConstTyId::invalid(db, InvalidCause::Other);
            }
            return ConstTyId::invalid(db, cause);
        }
    };

    match check_const_argument_type_with_observations(
        db,
        evaluated.ty(db),
        Some(validated.expected_ty),
        observations,
    ) {
        Ok(ty) => evaluated.swap_ty(db, ty),
        Err(failure) => {
            *origin = failure.origin();
            evaluated.swap_ty(db, TyId::invalid(db, failure.into_cause()))
        }
    }
}

pub(crate) fn invalid_cause_from_ctfe_error<'db>(
    db: &'db dyn HirAnalysisDb,
    owner: crate::analysis::ty::ty_check::BodyOwner<'db>,
    err: CtfeError<'db>,
) -> InvalidCause<'db> {
    let (owner, root_err, origin) = root_ctfe_error(db, owner, &err);
    let Some(body) = owner.body(db) else {
        return InvalidCause::Other;
    };
    let expr = || origin_expr_for_const_eval_diag(db, body, origin);
    match root_err {
        CtfeError::PendingDependency { .. } => InvalidCause::PendingDependency(
            crate::analysis::ty::trait_resolution::PendingReason::Input,
            None,
        ),
        CtfeError::AssertionFailed { message, .. } => InvalidCause::ConstEvalAssertionFailed {
            body,
            expr: expr(),
            message: message.clone(),
        },
        CtfeError::Aborted { abort, .. } => InvalidCause::ConstEvalAborted {
            body,
            expr: expr(),
            abort: *abort,
        },
        CtfeError::DivisionByZero { .. } => {
            InvalidCause::ConstEvalDivisionByZero { body, expr: expr() }
        }
        CtfeError::OutOfBounds { .. } => InvalidCause::ConstEvalOutOfBounds { body, expr: expr() },
        CtfeError::InvalidOperation { message, .. } => InvalidCause::ConstEvalInvalidOperation {
            body,
            expr: expr(),
            message: message.clone(),
        },
        CtfeError::UserFail { report, .. } => InvalidCause::ConstEvalUserFail {
            body,
            expr: expr(),
            report: report.clone(),
        },
        CtfeError::InvalidBorrow { .. } => {
            InvalidCause::ConstEvalInvalidBorrow { body, expr: expr() }
        }
        CtfeError::InvalidProviderUse { .. } => {
            InvalidCause::ConstEvalInvalidProviderUse { body, expr: expr() }
        }
        CtfeError::VariantMismatch { .. } => {
            InvalidCause::ConstEvalVariantMismatch { body, expr: expr() }
        }
        CtfeError::UninitializedLocal { .. } => {
            InvalidCause::ConstEvalUninitializedLocal { body, expr: expr() }
        }
        CtfeError::ArithmeticOverflow { .. } => {
            InvalidCause::ConstEvalArithmeticOverflow { body, expr: expr() }
        }
        CtfeError::NegativeExponent { .. } => {
            InvalidCause::ConstEvalNegativeExponent { body, expr: expr() }
        }
        CtfeError::StepLimitExceeded { .. } => {
            InvalidCause::ConstEvalStepLimitExceeded { body, expr: expr() }
        }
        CtfeError::RecursionLimitExceeded { .. } => {
            InvalidCause::ConstEvalRecursionLimitExceeded { body, expr: expr() }
        }
        CtfeError::LimitExceeded(cause) => InvalidCause::ConstEvalInvalidOperation {
            body,
            expr: expr(),
            message: cause.format_message(),
        },
        CtfeError::RecursiveConst { .. } => {
            InvalidCause::ConstEvalRecursiveConst { body, expr: expr() }
        }
        CtfeError::NonConstCall { .. } => {
            InvalidCause::ConstEvalNonConstCall { body, expr: expr() }
        }
        CtfeError::CapabilityDenied { required, .. } => InvalidCause::ConstEvalCapabilityDenied {
            body,
            expr: expr(),
            required: *required,
        },
        CtfeError::InvalidBody { .. } => InvalidCause::Other,
        CtfeError::BodyCheckFailed { diagnostic, .. } => InvalidCause::ConstEvalBodyCheck {
            body,
            expr: expr(),
            diagnostic: *diagnostic,
        },
        CtfeError::NotConstEvaluable { .. } => {
            InvalidCause::ConstEvalUnsupported { body, expr: expr() }
        }
        CtfeError::CalleeError { .. } => {
            unreachable!("root_ctfe_error must unwrap callee failures")
        }
    }
}

pub(crate) fn invalid_cause_from_eval_failure<'db>(
    db: &'db dyn HirAnalysisDb,
    owner: BodyOwner<'db>,
    failure: EvalFailure<'db>,
) -> InvalidCause<'db> {
    match failure {
        EvalFailure::Ctfe(err) => invalid_cause_from_ctfe_error(db, owner, err),
        EvalFailure::Invariant { origin, message } => {
            let Some(body) = owner.body(db) else {
                return InvalidCause::Other;
            };
            InvalidCause::ConstEvalInvariant {
                body,
                expr: origin_expr_for_const_eval_diag(db, body, origin),
                message,
            }
        }
    }
}

/// Renders a compile-time evaluation failure on `const_owner` as a structured
/// diagnostic, wrapping it with a primary label at `revealed_site` when that
/// site resolves to a different span than the underlying fault.
pub fn const_eval_failure_diagnostic<'db>(
    db: &'db dyn SpannedHirAnalysisDb,
    const_owner: BodyOwner<'db>,
    failure: EvalFailure<'db>,
    revealed_site: Option<SemanticDiagnosticSpan<'db>>,
) -> Option<CompleteDiagnostic> {
    let cause = invalid_cause_from_eval_failure(db, const_owner, failure);
    let fallback_span = const_owner
        .body(db)
        .map(|body| body.span().into())
        .unwrap_or_else(DynLazySpan::invalid);
    let fault = TyId::invalid(db, cause).emit_diag(db, fallback_span)?;
    let diag = fault.to_complete(db);
    let site_span = revealed_site.and_then(|site| site.resolve(db));
    match site_span {
        Some(site_span) if diag.primary_span().as_ref() != Some(&site_span) => {
            Some(revealed_const_fault_with_span(
                db,
                &fault,
                "while evaluating this",
                Some(site_span),
                GlobalErrorCode::new(DiagnosticPass::TypeDefinition, 73),
            ))
        }
        _ => Some(diag),
    }
}

pub(crate) fn root_ctfe_error<'a, 'db>(
    db: &'db dyn HirAnalysisDb,
    owner: crate::analysis::ty::ty_check::BodyOwner<'db>,
    err: &'a CtfeError<'db>,
) -> (
    crate::analysis::ty::ty_check::BodyOwner<'db>,
    &'a CtfeError<'db>,
    SemOrigin<'db>,
) {
    match err {
        CtfeError::CalleeError { callee, source, .. } => {
            root_ctfe_error(db, callee.key(db).owner(db), source)
        }
        CtfeError::NotConstEvaluable { origin }
        | CtfeError::AssertionFailed { origin, .. }
        | CtfeError::Aborted { origin, .. }
        | CtfeError::InvalidOperation { origin, .. }
        | CtfeError::PendingDependency { origin, .. }
        | CtfeError::UserFail { origin, .. }
        | CtfeError::InvalidBorrow { origin }
        | CtfeError::InvalidProviderUse { origin }
        | CtfeError::NonConstCall { origin }
        | CtfeError::CapabilityDenied { origin, .. }
        | CtfeError::InvalidBody { origin }
        | CtfeError::BodyCheckFailed { origin, .. }
        | CtfeError::DivisionByZero { origin }
        | CtfeError::ArithmeticOverflow { origin }
        | CtfeError::NegativeExponent { origin }
        | CtfeError::OutOfBounds { origin }
        | CtfeError::VariantMismatch { origin }
        | CtfeError::UninitializedLocal { origin }
        | CtfeError::StepLimitExceeded { origin }
        | CtfeError::RecursionLimitExceeded { origin }
        | CtfeError::RecursiveConst { origin } => (owner, err, *origin),
        CtfeError::LimitExceeded(cause) => (owner, err, cause.origin),
    }
}

pub(crate) fn origin_expr_for_const_eval_diag<'db>(
    db: &'db dyn HirAnalysisDb,
    body: Body<'db>,
    origin: SemOrigin<'db>,
) -> crate::hir_def::ExprId {
    match origin {
        SemOrigin::Expr(expr) => expr,
        SemOrigin::Stmt(stmt) => {
            stmt_primary_expr_for_const_eval_diag(db, body, stmt).unwrap_or_else(|| body.expr(db))
        }
        SemOrigin::Pat(_) | SemOrigin::Body(_) | SemOrigin::Synthetic => body.expr(db),
    }
}

fn stmt_primary_expr_for_const_eval_diag<'db>(
    db: &'db dyn HirAnalysisDb,
    body: Body<'db>,
    stmt: crate::hir_def::StmtId,
) -> Option<crate::hir_def::ExprId> {
    match stmt.data(db, body).clone().to_opt()? {
        Stmt::Let(_, _, expr, _) | Stmt::Return(expr) => expr,
        Stmt::Yield(expr) | Stmt::Expr(expr) => Some(expr),
        Stmt::For(_, expr, ..) => Some(expr),
        Stmt::While(_, _) | Stmt::Loop(_) | Stmt::Continue | Stmt::Break => None,
    }
}

pub(crate) fn const_ty_from_sem_const<'db>(
    db: &'db dyn HirAnalysisDb,
    value: SemConstId<'db>,
) -> ConstTyId<'db> {
    if let &SemConstValue::Description(term) = value.value(db) {
        if crate::analysis::semantic::consts::verify_sem_const_description_shape(db, value).is_err()
        {
            return ConstTyId::invalid(db, InvalidCause::Other);
        }
        return term;
    }
    match SConst::from_trusted_source(db, value) {
        SConst::Value(value) => ConstTyId::new(db, ConstTyData::Value(value)),
        SConst::Description(value) | SConst::Evidence(value) => {
            ConstTyId::new(db, ConstTyData::Description(value))
        }
        SConst::Invalid(value) => ConstTyId::new(
            db,
            ConstTyData::Invalid(crate::analysis::semantic::sem_const_ty(db, value)),
        ),
        SConst::Ref(..) => unreachable!("interned constant cannot contain a selected reference"),
    }
}

pub(crate) fn assumptions_for_body<'db>(
    db: &'db dyn HirAnalysisDb,
    body: Body<'db>,
) -> PredicateListId<'db> {
    assumptions_for_body_with_observations(db, body).0
}

pub(crate) fn assumptions_for_body_with_observations<'db>(
    db: &'db dyn HirAnalysisDb,
    body: Body<'db>,
) -> (
    PredicateListId<'db>,
    crate::analysis::semantic::access::trust::EvalObservations<'db>,
) {
    let (base, obs) = const_body_assumptions_with_observations(db, body.scope());
    let (extended, ext_obs) = base.extend_all_bounds_with_observations(db);
    (extended, obs.union(db, ext_obs))
}

/// Base predicates available to a const body, shared by type checking and CTFE.
pub(crate) fn const_body_assumptions<'db>(
    db: &'db dyn HirAnalysisDb,
    scope: ScopeId<'db>,
) -> PredicateListId<'db> {
    const_body_assumptions_with_observations(db, scope).0
}

pub(crate) fn const_body_assumptions_with_observations<'db>(
    db: &'db dyn HirAnalysisDb,
    scope: ScopeId<'db>,
) -> (
    PredicateListId<'db>,
    crate::analysis::semantic::access::trust::EvalObservations<'db>,
) {
    let mut parent_item = scope.parent_item(db);
    while let Some(ItemKind::Body(parent)) = parent_item {
        parent_item = parent.scope().parent_item(db);
    }

    let (assumptions, mut obs) = match parent_item {
        // A const body has no mode: a `mut?` bound is plain in it.
        Some(ItemKind::Func(func)) => {
            let (preds, obs) = crate::semantic::func_body_assumptions_with_observations(db, func);
            (preds.at_mode(db, None), obs)
        }
        Some(ItemKind::Trait(trait_)) => {
            let (declared, obs) = collect_constraints_with_observations(db, trait_.into());
            let self_predicate =
                PredicateListId::new(db, vec![crate::semantic::trait_self_predicate(db, trait_)]);
            (
                declared
                    .instantiate_identity()
                    .merge(db, self_predicate)
                    .at_mode(db, None),
                obs,
            )
        }
        item => item.and_then(GenericParamOwner::from_item_opt).map_or_else(
            || {
                (
                    PredicateListId::empty_list(db),
                    crate::analysis::semantic::access::trust::EvalObservations::EMPTY,
                )
            },
            |owner| {
                let (preds, obs) = collect_constraints_with_observations(db, owner);
                (preds.instantiate_identity(), obs)
            },
        ),
    };

    if let ScopeId::Item(ItemKind::Body(body)) = scope
        && let Some(domain) = ConstCaptureDomain::of_body(db, body)
        && domain.before.is_some()
        && let Some(prefix) = ConstCaptureEnv::Identity(domain).complete(db)
    {
        let (projected, proj_obs) = project_assumptions_with_observations(db, assumptions, &prefix);
        obs = obs.union(db, proj_obs);
        (projected, obs)
    } else {
        (assumptions, obs)
    }
}

/// What `assumptions` say about the parameters `prefix` covers, for the body
/// of a default, which is evaluated with only those parameters. It can't
/// assume a predicate on its own or a later parameter, such as a trait's
/// `Self: Trait<.., L>` in the default of `L`, but it keeps what such a
/// predicate implies of the parameters before it: a supertrait, or the trait
/// itself where only an associated type binding names a later one.
fn project_assumptions_with_observations<'db>(
    db: &'db dyn HirAnalysisDb,
    assumptions: PredicateListId<'db>,
    prefix: &CompleteSubst<'db>,
) -> (
    PredicateListId<'db>,
    crate::analysis::semantic::access::trust::EvalObservations<'db>,
) {
    let expressible = |ty: TyId<'db>| {
        !matches!(
            substitute_complete(db, ty, prefix),
            Err(SubstError::MissingArgument { .. })
        )
    };
    let (extended, obs) = assumptions.extend_all_bounds_with_observations(db);
    let predicates: IndexSet<_> = extended
        .list(db)
        .iter()
        .filter(|predicate| predicate.args(db).iter().all(|&arg| expressible(arg)))
        .map(|predicate| {
            let mut bindings = predicate.assoc_type_bindings(db).clone();
            bindings.retain(|_, ty| expressible(*ty));
            TraitInstId::new(
                db,
                predicate.def(db),
                predicate.args(db).clone(),
                bindings,
                predicate.mode(db),
            )
        })
        .collect();
    (
        PredicateListId::new(db, predicates.into_iter().collect::<Vec<_>>()),
        obs,
    )
}

fn evaluate_const_ty_cycle_initial<'db>(
    _db: &'db dyn HirAnalysisDb,
    _: salsa::Id,
    const_ty: ConstTyId<'db>,
    _expected_ty: Option<TyId<'db>>,
    _caller: Option<CallerContext<'db>>,
) -> (
    ConstTyId<'db>,
    ArgumentFailureOrigin,
    crate::analysis::semantic::access::trust::EvalObservations<'db>,
) {
    (
        const_ty,
        ArgumentFailureOrigin::Application,
        crate::analysis::semantic::access::trust::EvalObservations::EMPTY,
    )
}

fn non_cycle_const_failure<'db>(db: &'db dyn HirAnalysisDb, const_ty: ConstTyId<'db>) -> bool {
    let cause = match const_ty.data(db) {
        ConstTyData::Invalid(ty) => ty.invalid_cause(db),
        _ => const_ty.ty(db).invalid_cause(db),
    };
    matches!(
        cause,
        Some(cause) if !matches!(cause, InvalidCause::TypeLoweringCycle | InvalidCause::Other)
    )
}

/// Keeps an oscillating ill-formed evaluation cycle from toggling between an
/// invalid evaluation and a recovered value past the bounded fixpoint window,
/// locking in the real failure once seen.
fn evaluate_const_ty_cycle_fn<'db>(
    db: &'db dyn HirAnalysisDb,
    cycle: &salsa::Cycle,
    last: &(
        ConstTyId<'db>,
        ArgumentFailureOrigin,
        crate::analysis::semantic::access::trust::EvalObservations<'db>,
    ),
    mut value: (
        ConstTyId<'db>,
        ArgumentFailureOrigin,
        crate::analysis::semantic::access::trust::EvalObservations<'db>,
    ),
    _const_ty: ConstTyId<'db>,
    _expected_ty: Option<TyId<'db>>,
    _caller: Option<CallerContext<'db>>,
) -> (
    ConstTyId<'db>,
    ArgumentFailureOrigin,
    crate::analysis::semantic::access::trust::EvalObservations<'db>,
) {
    let observations = last.2.union(db, value.2);
    if last.0.ty(db).has_pending(db)
        || (!value.0.ty(db).has_pending(db)
            && cycle.iteration() >= 8
            && non_cycle_const_failure(db, last.0))
    {
        (last.0, last.1, observations)
    } else {
        value.2 = observations;
        value
    }
}

pub(crate) fn const_ty_from_assoc_const_use<'db>(
    db: &'db dyn HirAnalysisDb,
    assoc: AssocConstUse<'db>,
) -> Option<ConstTyId<'db>> {
    let mut observations = crate::analysis::semantic::access::trust::EvalObservations::EMPTY;
    const_ty_from_assoc_const_use_with_observations(db, assoc, &mut observations)
}

fn const_ty_from_assoc_const_use_with_observations<'db>(
    db: &'db dyn HirAnalysisDb,
    assoc: AssocConstUse<'db>,
    observations: &mut crate::analysis::semantic::access::trust::EvalObservations<'db>,
) -> Option<ConstTyId<'db>> {
    const_ty_from_trait_const_with_observations(
        db,
        assoc.solve_cx(db),
        assoc.inst(),
        assoc.name(),
        observations,
    )
}

/// Whether `start_body`'s value definition can re-enter `start_body` when
/// its const references (module consts and associated consts through their
/// selected impls or defaults) are resolved transitively.
///
/// This detects recursive associated-const definitions on *generic* impls at
/// the definition site: evaluation under the impl's own binder never errors
/// (param-dependent consts legitimately stay symbolic, and the recursive
/// fixpoint in `evaluate_const_ty` recovers with the unevaluated form), so
/// recursion is invisible to the evaluation result. The typed body's
/// registered const refs give the same resolution edges lowering will take;
/// refs whose resolution depends on unknown params (no impl selected) end
/// the walk — those are deferred to instantiation sites.
pub(crate) fn const_body_resolution_reenters<'db>(
    db: &'db dyn HirAnalysisDb,
    start_body: Body<'db>,
    start_expected: TyId<'db>,
    start_capture: &ConstCaptureEnv<'db>,
) -> bool {
    use crate::analysis::ty::ty_check::ConstRef;

    let mut visited = FxHashSet::default();
    visited.insert(start_body);
    let mut frontier = vec![(start_body, start_expected, start_capture.clone())];
    while let Some((body, expected, capture)) = frontier.pop() {
        let typed_body = &infer_body(db, BodyOwner::AnonConstBody { body, expected }).1;
        for cref in typed_body.const_refs() {
            let next = match cref {
                ConstRef::Const(const_) => const_
                    .body(db)
                    .to_opt()
                    .map(|next_body| (next_body, const_.ty(db), ConstCaptureEnv::Empty)),
                ConstRef::TraitConst { use_: assoc, .. } => {
                    // The recorded use is in the owning body's binder terms:
                    // `Self::B` in a trait default keeps `Self` as a param.
                    // Instantiate with the args this body is evaluated under
                    // so impl overrides resolve (a default-body cycle only
                    // closes through the concrete impl's override).
                    let assoc = assoc.with_inst(capture.specialize(db, assoc.inst()));
                    const_ty_from_assoc_const_use(db, assoc).and_then(|const_ty| {
                        match const_ty.data(db) {
                            ConstTyData::UnEvaluated {
                                body,
                                ty: Some(ty),
                                capture,
                                ..
                            } => Some((*body, *ty, capture.clone())),
                            _ => None,
                        }
                    })
                }
                ConstRef::InherentConst(use_) => {
                    let use_ = if let Some(subst) = capture.complete(db) {
                        InherentConstUse::new(
                            use_.origin_scope(),
                            use_.assumptions(),
                            use_.impl_(),
                            super::subst::substitute_complete(db, use_.receiver_ty(), &subst)
                                .expect("recursive inherent const uses its capture domain"),
                            use_.name(),
                        )
                    } else {
                        use_
                    };
                    const_ty_from_inherent_const_use(db, use_).and_then(|const_ty| {
                        match const_ty.data(db) {
                            ConstTyData::UnEvaluated {
                                body,
                                ty: Some(ty),
                                capture,
                                ..
                            } => Some((*body, *ty, capture.clone())),
                            _ => None,
                        }
                    })
                }
            };
            let Some((next_body, next_expected, next_capture)) = next else {
                continue;
            };
            if next_body == start_body {
                return true;
            }
            if next_expected.has_invalid(db) || !visited.insert(next_body) {
                continue;
            }
            frontier.push((next_body, next_expected, next_capture));
        }
    }
    false
}

/// Builds the abstract (unevaluated) form of a trait-const use. Evaluation is
/// deferred to the use position so the const can be retyped to the position's
/// expected type (e.g. an integer trait const used as an array length), while
/// the carried `AssocConstUse` keeps the trait goal visible to
/// well-formedness checking.
pub(crate) fn abstract_const_ty_from_assoc_const_use<'db>(
    db: &'db dyn HirAnalysisDb,
    assoc: AssocConstUse<'db>,
    expected_ty: TyId<'db>,
) -> ConstTyId<'db> {
    ConstTyId::new(
        db,
        ConstTyData::Abstract(
            ConstExprId::new(db, ConstExpr::TraitConst(assoc)),
            expected_ty,
        ),
    )
}

/// Evaluates `evaluated` (the result of resolving an associated-const use) and
/// returns it, falling back to an `Abstract` const built from `abstract_expr`
/// when the use can't be evaluated yet (generic receiver). Invalid selected
/// results retain their diagnostic cause. Shared by the trait-const and
/// inherent-const entry points so the two paths can't drift.
fn selected_const_requires_original_use<'db>(
    db: &'db dyn HirAnalysisDb,
    evaluated: ConstTyId<'db>,
) -> bool {
    match evaluated.data(db) {
        ConstTyData::UnEvaluated { .. } => true,
        ConstTyData::Computation { description, .. } => match description.repr() {
            ConstRepr::Term(term) => selected_const_requires_original_use(db, *term),
            ConstRepr::Value(_) => false,
            ConstRepr::Deferred(_) => true,
        },
        ConstTyData::Abstract(expr, _) => !matches!(
            expr.data(db),
            ConstExpr::TraitConst(_) | ConstExpr::InherentConst(_)
        ),
        _ => false,
    }
}

fn const_ty_or_abstract_with_observations<'db>(
    db: &'db dyn HirAnalysisDb,
    abstract_expr: ConstExpr<'db>,
    evaluated: Option<ConstTyId<'db>>,
    expected_ty: TyId<'db>,
    observations: &mut crate::analysis::semantic::access::trust::EvalObservations<'db>,
) -> ConstTyId<'db> {
    let to_abstract = |expr: ConstExpr<'db>| {
        ConstTyId::new(
            db,
            ConstTyData::Abstract(ConstExprId::new(db, expr), expected_ty),
        )
    };
    let Some(evaluated) = evaluated else {
        return to_abstract(abstract_expr);
    };
    let (evaluated, _, eval_obs) =
        evaluate_const_ty_in_context_with_observations(db, evaluated, Some(expected_ty), None);
    *observations = observations.union(db, eval_obs);
    if evaluated.ty(db).has_invalid(db) {
        return evaluated;
    }
    if selected_const_requires_original_use(db, evaluated) {
        return to_abstract(abstract_expr);
    }
    evaluated
}

pub(crate) fn const_ty_or_abstract_from_assoc_const_use<'db>(
    db: &'db dyn HirAnalysisDb,
    assoc: AssocConstUse<'db>,
    expected_ty: TyId<'db>,
) -> Option<ConstTyId<'db>> {
    const_ty_or_abstract_from_assoc_const_use_with_observations(db, assoc, expected_ty).0
}

pub(crate) fn const_ty_or_abstract_from_assoc_const_use_with_observations<'db>(
    db: &'db dyn HirAnalysisDb,
    assoc: AssocConstUse<'db>,
    expected_ty: TyId<'db>,
) -> (
    Option<ConstTyId<'db>>,
    crate::analysis::semantic::access::trust::EvalObservations<'db>,
) {
    let mut obs = crate::analysis::semantic::access::trust::EvalObservations::EMPTY;
    let selected = const_ty_from_assoc_const_use_with_observations(db, assoc, &mut obs);
    let value = const_ty_or_abstract_with_observations(
        db,
        ConstExpr::TraitConst(assoc),
        selected,
        expected_ty,
        &mut obs,
    );
    (Some(value), obs)
}

pub(super) fn const_ty_from_trait_const<'db>(
    db: &'db dyn HirAnalysisDb,
    solve_cx: TraitSolveCx<'db>,
    inst: TraitInstId<'db>,
    name: IdentId<'db>,
) -> Option<ConstTyId<'db>> {
    let mut observations = crate::analysis::semantic::access::trust::EvalObservations::EMPTY;
    const_ty_from_trait_const_with_observations(db, solve_cx, inst, name, &mut observations)
}

fn const_ty_from_trait_const_with_observations<'db>(
    db: &'db dyn HirAnalysisDb,
    solve_cx: TraitSolveCx<'db>,
    inst: TraitInstId<'db>,
    name: IdentId<'db>,
    observations: &mut crate::analysis::semantic::access::trust::EvalObservations<'db>,
) -> Option<ConstTyId<'db>> {
    let (selected, obs) =
        super::trait_def::resolve_trait_impl_instance_with_observations(db, solve_cx, inst);
    *observations = observations.union(db, obs);
    match selected {
        Selection::PendingDependency(reason) => Some(ConstTyId::invalid(
            db,
            InvalidCause::PendingDependency(reason, None),
        )),
        Selection::Unique(resolved) => {
            const_ty_from_resolved_trait_const(db, solve_cx, resolved, name)
        }
        Selection::NotFound | Selection::Ambiguous(_) => None,
    }
}

pub(crate) fn const_ty_from_resolved_trait_const<'db>(
    db: &'db dyn HirAnalysisDb,
    solve_cx: TraitSolveCx<'db>,
    resolved: ResolvedImplInstance<'db>,
    name: IdentId<'db>,
) -> Option<ConstTyId<'db>> {
    if resolved.selected().is_pending_derive(db) {
        return Some(ConstTyId::invalid(
            db,
            InvalidCause::PendingDependency(
                crate::analysis::ty::trait_resolution::PendingReason::Derive,
                None,
            ),
        ));
    }
    if name.data(db) == "BITS"
        && let Some(bits) = super::sol_codec::sol_codec_bits(db, resolved)
    {
        return Some(bits);
    }
    let inst = resolved.trait_inst();
    let trait_ = inst.def(db);
    let (body, template_ty, subst) =
        selected_assoc_const_body_template(db, solve_cx, resolved, name)?;
    let template_ty = Some(template_ty);
    let capture = ConstCaptureEnv::from_subst(db, subst);

    let declared_ty = trait_
        .const_(db, name)
        .and_then(|v| v.ty_binder(db))
        .map(|b| b.instantiate(db, inst.args(db)));

    Some(ConstTyId::unevaluated(
        db,
        Partial::Present(body),
        template_ty,
        declared_ty,
        capture,
        UnevaluatedConstPolicy::Evaluate,
    ))
}

/// Recovers the instantiated generic arguments of an inherent `impl` for the
/// given receiver type by unifying the impl self type with `receiver_ty` in
/// `table`. The impl params and self type are instantiated under a single
/// binder so the fresh inference vars are shared.
///
/// This is the single home for the receiver-unification logic shared by
/// expression/pattern type checking and CTFE.
pub(crate) fn unify_inherent_impl_receiver<'db>(
    db: &'db dyn HirAnalysisDb,
    table: &mut UnificationTable<'db>,
    impl_: crate::hir_def::Impl<'db>,
    receiver_ty: TyId<'db>,
) -> Option<Vec<TyId<'db>>> {
    let receiver_ty = if receiver_ty.contains_type_eval(db) {
        crate::analysis::ty::normalize::normalize_ty(
            db,
            receiver_ty,
            impl_.scope(),
            PredicateListId::empty_list(db),
        )
    } else {
        receiver_ty
    };
    let impl_ty = impl_.admissible_inherent_impl_ty(db)?;
    let mut bound: Vec<TyId<'db>> = collect_generic_params(db, impl_.into()).params(db).to_vec();
    bound.push(impl_ty);

    let mut inst = table.instantiate_with_fresh_vars(bound);
    let inst_ty = inst.pop().unwrap();
    table.unify(inst_ty, receiver_ty).ok()?;
    Some(inst.iter().map(|&ty| ty.fold_with(db, table)).collect())
}

fn inherent_const_bounds<'db>(
    db: &'db dyn HirAnalysisDb,
    impl_: crate::hir_def::Impl<'db>,
    args: &[TyId<'db>],
) -> Result<PredicateListId<'db>, super::trait_resolution::PendingReason> {
    use super::trait_resolution::constraint::{collect_decl_constraints, decl_bounds_pending};
    if let Some(reason) = decl_bounds_pending(db, impl_.into()) {
        return Err(reason);
    }
    Ok(collect_decl_constraints(db, impl_.into()).instantiate(db, args))
}

/// The declared type of an inherent const, instantiated for `receiver_ty`
/// within the given unification table (so inference vars stay connected to
/// the caller's inference context).
pub(crate) fn instantiate_inherent_const_decl_ty<'db>(
    db: &'db dyn HirAnalysisDb,
    table: &mut UnificationTable<'db>,
    impl_: crate::hir_def::Impl<'db>,
    receiver_ty: TyId<'db>,
    name: IdentId<'db>,
) -> Option<(
    TyId<'db>,
    Result<PredicateListId<'db>, super::trait_resolution::PendingReason>,
)> {
    let impl_args = unify_inherent_impl_receiver(db, table, impl_, receiver_ty)?;
    let decl_ty = inherent_const_decl_ty(db, impl_, name)?;
    let decl_ty = super::binder::Binder::bind(impl_.into(), decl_ty).instantiate(db, &impl_args);
    Some((
        table.instantiate_to_term(decl_ty),
        inherent_const_bounds(db, impl_, &impl_args),
    ))
}

/// Looks up the HIR body for an associated const defined in an inherent
/// `impl` block, returning both the body and the impl's instantiated generic
/// arguments (recovered by unifying the impl self type with `receiver_ty`).
pub(crate) fn inherent_const_body_and_impl_args<'db>(
    db: &'db dyn HirAnalysisDb,
    impl_: crate::hir_def::Impl<'db>,
    receiver_ty: TyId<'db>,
    name: IdentId<'db>,
) -> Option<(Body<'db>, Vec<TyId<'db>>)> {
    let body = impl_.const_(db, name)?.value_body(db)?;

    let mut table = UnificationTable::new(db);
    let impl_args = unify_inherent_impl_receiver(db, &mut table, impl_, receiver_ty)?;
    Some((body, impl_args))
}

/// The declared type of an inherent-impl associated const, still referencing
/// the impl's own generic parameters. Delegates to the const view so the
/// declared-type lowering lives in one place.
pub(crate) fn inherent_const_decl_ty<'db>(
    db: &'db dyn HirAnalysisDb,
    impl_: crate::hir_def::Impl<'db>,
    name: IdentId<'db>,
) -> Option<TyId<'db>> {
    impl_.const_(db, name)?.ty(db)
}

/// The declared type of an inherent const, instantiated for the given
/// receiver type.
pub(crate) fn inherent_const_expected_ty<'db>(
    db: &'db dyn HirAnalysisDb,
    impl_: crate::hir_def::Impl<'db>,
    receiver_ty: TyId<'db>,
    name: IdentId<'db>,
) -> Option<TyId<'db>> {
    let (_, impl_args) = inherent_const_body_and_impl_args(db, impl_, receiver_ty, name)?;
    inherent_const_decl_ty(db, impl_, name)
        .map(|ty| super::binder::Binder::bind(impl_.into(), ty).instantiate(db, &impl_args))
}

fn const_ty_from_inherent_const<'db>(
    db: &'db dyn HirAnalysisDb,
    solve_cx: TraitSolveCx<'db>,
    impl_: crate::hir_def::Impl<'db>,
    receiver_ty: TyId<'db>,
    name: IdentId<'db>,
) -> Option<ConstTyId<'db>> {
    let mut observations = crate::analysis::semantic::access::trust::EvalObservations::EMPTY;
    const_ty_from_inherent_const_with_observations(
        db,
        solve_cx,
        impl_,
        receiver_ty,
        name,
        &mut observations,
    )
}

fn const_ty_from_inherent_const_with_observations<'db>(
    db: &'db dyn HirAnalysisDb,
    solve_cx: TraitSolveCx<'db>,
    impl_: crate::hir_def::Impl<'db>,
    receiver_ty: TyId<'db>,
    name: IdentId<'db>,
    observations: &mut crate::analysis::semantic::access::trust::EvalObservations<'db>,
) -> Option<ConstTyId<'db>> {
    let (body, impl_args) = inherent_const_body_and_impl_args(db, impl_, receiver_ty, name)?;
    use super::trait_resolution::{GoalSatisfiability, is_goal_satisfiable_with_evidence};
    let bounds = match inherent_const_bounds(db, impl_, &impl_args) {
        Ok(bounds) => bounds,
        Err(reason) => {
            return Some(ConstTyId::invalid(
                db,
                InvalidCause::PendingDependency(reason, None),
            ));
        }
    };
    for &goal in bounds.list(db) {
        let (result, obs) = is_goal_satisfiable_with_evidence(db, solve_cx, goal);
        *observations = observations.union(db, obs);
        if let GoalSatisfiability::PendingDependency(reason) = result {
            return Some(ConstTyId::invalid(
                db,
                InvalidCause::PendingDependency(reason, None),
            ));
        }
        if !result.proves(db, goal) {
            return Some(ConstTyId::invalid(db, InvalidCause::Other));
        }
    }
    let template_ty = inherent_const_decl_ty(db, impl_, name);
    let declared_ty = template_ty
        .map(|ty| super::binder::Binder::bind(impl_.into(), ty).instantiate(db, &impl_args));
    Some(ConstTyId::unevaluated(
        db,
        Partial::Present(body),
        template_ty,
        declared_ty,
        ConstCaptureEnv::bound(db, impl_.into(), None, impl_args),
        UnevaluatedConstPolicy::Evaluate,
    ))
}

pub(crate) fn const_ty_from_inherent_const_use<'db>(
    db: &'db dyn HirAnalysisDb,
    use_: super::assoc_const::InherentConstUse<'db>,
) -> Option<ConstTyId<'db>> {
    let mut observations = crate::analysis::semantic::access::trust::EvalObservations::EMPTY;
    const_ty_from_inherent_const_use_with_observations(db, use_, &mut observations)
}

fn const_ty_from_inherent_const_use_with_observations<'db>(
    db: &'db dyn HirAnalysisDb,
    use_: super::assoc_const::InherentConstUse<'db>,
    observations: &mut crate::analysis::semantic::access::trust::EvalObservations<'db>,
) -> Option<ConstTyId<'db>> {
    const_ty_from_inherent_const_with_observations(
        db,
        TraitSolveCx::new(db, use_.origin_scope()).with_assumptions(use_.assumptions()),
        use_.impl_(),
        use_.receiver_ty(),
        use_.name(),
        observations,
    )
}

/// Like [`const_ty_or_abstract_from_assoc_const_use`], but for inherent-impl
/// consts: falls back to an abstract const when the receiver isn't concrete
/// enough to evaluate yet (e.g. inside a generic impl).
pub(crate) fn const_ty_or_abstract_from_inherent_const_use<'db>(
    db: &'db dyn HirAnalysisDb,
    use_: super::assoc_const::InherentConstUse<'db>,
    expected_ty: TyId<'db>,
) -> Option<ConstTyId<'db>> {
    const_ty_or_abstract_from_inherent_const_use_with_observations(db, use_, expected_ty).0
}

pub(crate) fn const_ty_or_abstract_from_inherent_const_use_with_observations<'db>(
    db: &'db dyn HirAnalysisDb,
    use_: super::assoc_const::InherentConstUse<'db>,
    expected_ty: TyId<'db>,
) -> (
    Option<ConstTyId<'db>>,
    crate::analysis::semantic::access::trust::EvalObservations<'db>,
) {
    let mut obs = crate::analysis::semantic::access::trust::EvalObservations::EMPTY;
    let selected = const_ty_from_inherent_const_use_with_observations(db, use_, &mut obs);
    let value = const_ty_or_abstract_with_observations(
        db,
        ConstExpr::InherentConst(use_),
        selected,
        expected_ty,
        &mut obs,
    );
    (Some(value), obs)
}

// FIXME: When we add type inference, we need to use the inference engine to
// check the type of the expression instead of this function.
pub(crate) fn check_const_ty<'db>(
    db: &'db dyn HirAnalysisDb,
    const_ty_ty: TyId<'db>,
    expected_ty: Option<TyId<'db>>,
    table: &mut UnificationTable<'db>,
) -> Result<TyId<'db>, InvalidCause<'db>> {
    check_const_argument_type(db, const_ty_ty, expected_ty, table)
        .map_err(ArgumentFailure::into_cause)
}

pub(crate) fn check_const_argument_type_with_observations<'db>(
    db: &'db dyn HirAnalysisDb,
    const_ty_ty: TyId<'db>,
    expected_ty: Option<TyId<'db>>,
    observations: &mut crate::analysis::semantic::access::trust::EvalObservations<'db>,
) -> Result<TyId<'db>, ArgumentFailure<'db>> {
    let mut table = UnificationTable::new(db);
    let res = check_const_argument_type(db, const_ty_ty, expected_ty, &mut table);
    *observations = observations.union(db, table.take_observations());
    res
}

pub(crate) fn check_const_argument_type<'db>(
    db: &'db dyn HirAnalysisDb,
    const_ty_ty: TyId<'db>,
    expected_ty: Option<TyId<'db>>,
    table: &mut UnificationTable<'db>,
) -> Result<TyId<'db>, ArgumentFailure<'db>> {
    if let Some(cause) = const_ty_ty.invalid_cause(db) {
        return Err(ArgumentFailure::Forwarded(cause));
    }

    if let Some(reason) = super::visitor::pending_reason(db, const_ty_ty) {
        if let Some(expected) = expected_ty
            && super::visitor::has_only_pending_errors(db, const_ty_ty)
        {
            // A probe can bind inference variables in one component before another
            // rules out the application. Only the settled path below commits bindings.
            let snapshot = table.snapshot();
            let result = table.probe_partial_match(expected, const_ty_ty);
            table.rollback_to(snapshot);
            if matches!(result, Err(super::unify::UnificationError::TypeMismatch)) {
                return Err(ArgumentFailure::Local(InvalidCause::ConstTyMismatch {
                    expected,
                    given: const_ty_ty,
                }));
            }
        }
        return Err(ArgumentFailure::Forwarded(InvalidCause::PendingDependency(
            reason, None,
        )));
    }
    if const_ty_ty.has_invalid(db) {
        return Err(ArgumentFailure::Forwarded(InvalidCause::Other));
    }

    let Some(expected_ty) = expected_ty else {
        return Ok(const_ty_ty);
    };

    match table.unify(expected_ty, const_ty_ty) {
        Ok(()) => Ok(expected_ty),
        Err(super::unify::UnificationError::PendingDependency) => {
            let reason = super::visitor::pending_reason(db, expected_ty)
                .unwrap_or(super::trait_resolution::PendingReason::Input);
            Err(ArgumentFailure::Forwarded(InvalidCause::PendingDependency(
                reason, None,
            )))
        }
        Err(_) => {
            let invalid = InvalidCause::ConstTyMismatch {
                expected: expected_ty,
                given: const_ty_ty,
            };
            Err(ArgumentFailure::Local(invalid))
        }
    }
}

impl<'db> ConstTyId<'db> {
    /// Construct a type-level integer from a trusted literal payload.
    pub fn integer(db: &'db dyn HirAnalysisDb, ty: TyId<'db>, value: BigInt) -> Self {
        const_ty_from_sem_const(db, int_const(db, ty, value))
    }

    pub fn integer_value(self, db: &'db dyn HirAnalysisDb) -> Option<BigInt> {
        let value = match self.data(db) {
            ConstTyData::Value(value) => value.value(),
            ConstTyData::Description(value) => *value,
            _ => return None,
        };
        match value.value(db) {
            SemConstValue::Scalar {
                value: SemConstScalar::Int { value },
                ..
            } => Some(value.clone()),
            _ => None,
        }
    }

    pub fn ty(self, db: &'db dyn HirAnalysisDb) -> TyId<'db> {
        match self.data(db) {
            ConstTyData::TyVar(_, ty) => *ty,
            ConstTyData::TyParam(_, ty) => *ty,
            ConstTyData::Value(value) => crate::analysis::semantic::sem_const_ty(db, value.value()),
            ConstTyData::Description(value) => crate::analysis::semantic::sem_const_ty(db, *value),
            ConstTyData::Invalid(ty) => *ty,
            ConstTyData::Computation { description, .. } => description.ty(),
            ConstTyData::Abstract(_, ty) => *ty,
            ConstTyData::UnEvaluated { ty, .. } => {
                ty.unwrap_or_else(|| TyId::invalid(db, InvalidCause::Other))
            }
        }
    }

    pub fn pretty_print_with_mode(self, db: &'db dyn HirAnalysisDb, mode: TypePrintMode) -> String {
        if matches!(mode, TypePrintMode::Concrete)
            && let Some(env) = const_canon_env(db, self)
        {
            let concretized =
                canonicalize_const_ty_for_mode(db, self, env, ConstCanonMode::Display);
            if concretized != self {
                return concretized.pretty_print_with_mode(db, TypePrintMode::Symbolic);
            }
        }
        self.pretty_print_symbolic(db)
    }

    pub fn pretty_print_concrete(self, db: &'db dyn HirAnalysisDb) -> String {
        self.pretty_print_with_mode(db, TypePrintMode::Concrete)
    }

    fn pretty_print_symbolic(self, db: &'db dyn HirAnalysisDb) -> String {
        match &self.data(db) {
            ConstTyData::TyVar(var, _) => var.pretty_print(),
            ConstTyData::TyParam(param, ty) => {
                format!("const {}: {}", param.pretty_print(db), ty.pretty_print(db))
            }
            ConstTyData::Value(value) => value.value().pretty_print(db),
            ConstTyData::Description(value) => value.pretty_print(db),
            ConstTyData::Invalid(_) => "<invalid>".to_string(),
            ConstTyData::Computation { description, .. } => match description.repr() {
                ConstRepr::Value(value) => value.value().pretty_print(db),
                ConstRepr::Term(term) => term.pretty_print_symbolic(db),
                ConstRepr::Deferred(_) => "<deferred>".to_string(),
            },
            ConstTyData::Abstract(expr, _) => expr.pretty_print(db),
            ConstTyData::UnEvaluated {
                body,
                ty,
                const_def,
                capture,
                ..
            } => {
                if let Some(const_def) = const_def
                    && let Some(name) = const_def.name(db).to_opt()
                {
                    return format!("const {}", name.data(db));
                }

                let expr = body.expr(db);
                let generic_args = match capture {
                    ConstCaptureEnv::Bound(subst) => subst.values(),
                    ConstCaptureEnv::Empty | ConstCaptureEnv::Identity(_) => &[],
                };
                if let Some(rendered) = pretty_print_const_body_expr(
                    db,
                    *body,
                    expr,
                    &generic_const_param_display_map(db, *body, generic_args),
                ) {
                    return rendered;
                }

                let fallback = self.evaluate(db, *ty);
                if fallback != self {
                    return fallback.pretty_print(db);
                }

                "const value".into()
            }
        }
    }

    pub(super) fn pretty_print(self, db: &'db dyn HirAnalysisDb) -> String {
        self.pretty_print_with_mode(db, TypePrintMode::Concrete)
    }

    pub fn evaluate(self, db: &'db dyn HirAnalysisDb, expected_ty: Option<TyId<'db>>) -> Self {
        evaluate_const_ty(db, self, expected_ty).0
    }

    pub(super) fn from_body(
        db: &'db dyn HirAnalysisDb,
        body: Body<'db>,
        ty: Option<TyId<'db>>,
        const_def: Option<Const<'db>>,
    ) -> Self {
        let data = ConstTyData::UnEvaluated {
            body,
            ty,
            template_ty: ty,
            const_def,
            capture: ConstCaptureEnv::identity_for_body(db, body),
            policy: UnevaluatedConstPolicy::Evaluate,
        };
        Self::new(db, data)
    }

    pub fn from_opt_body(db: &'db dyn HirAnalysisDb, body: Partial<Body<'db>>) -> Self {
        match body {
            Partial::Present(body) => Self::from_body(db, body, None, None),
            Partial::Absent => Self::invalid(db, InvalidCause::ParseError),
        }
    }

    /// A deferred body interpreted through an explicit capture environment.
    pub(super) fn unevaluated(
        db: &'db dyn HirAnalysisDb,
        body: Partial<Body<'db>>,
        template_ty: Option<TyId<'db>>,
        ty: Option<TyId<'db>>,
        capture: ConstCaptureEnv<'db>,
        policy: UnevaluatedConstPolicy,
    ) -> Self {
        let Partial::Present(body) = body else {
            return Self::invalid(db, InvalidCause::ParseError);
        };
        let data = ConstTyData::UnEvaluated {
            body,
            ty,
            template_ty,
            const_def: None,
            capture,
            policy,
        };
        Self::new(db, data)
    }

    pub(super) fn with_ty(self, db: &'db dyn HirAnalysisDb, ty: TyId<'db>) -> Self {
        self.swap_ty(db, ty)
    }

    pub(super) fn invalid(db: &'db dyn HirAnalysisDb, cause: InvalidCause<'db>) -> Self {
        let ty = TyId::invalid(db, cause);
        let data = ConstTyData::Invalid(ty);
        Self::new(db, data)
    }

    pub(crate) fn swap_ty(self, db: &'db dyn HirAnalysisDb, ty: TyId<'db>) -> Self {
        let data = match self.data(db) {
            ConstTyData::TyVar(var, _) => ConstTyData::TyVar(var.clone(), ty),
            ConstTyData::TyParam(param, _) => ConstTyData::TyParam(param.clone(), ty),
            ConstTyData::Value(value) => {
                if ty.invalid_cause(db).is_some() {
                    return Self::new(db, ConstTyData::Invalid(ty));
                }
                match crate::analysis::semantic::retype_verified_sem_const(db, value.value(), ty)
                    .and_then(|value| VerifiedConstValueId::from_complete_execution(db, value).ok())
                {
                    Some(value) => ConstTyData::Value(value),
                    None => ConstTyData::Invalid(TyId::invalid(
                        db,
                        InvalidCause::ConstTyMismatch {
                            expected: ty,
                            given: self.ty(db),
                        },
                    )),
                }
            }
            ConstTyData::Description(value) => {
                if ty.invalid_cause(db).is_some() {
                    return Self::new(db, ConstTyData::Invalid(ty));
                }
                return crate::analysis::semantic::consts::retype_sem_const_description(
                    db, *value, ty,
                )
                .map_or_else(
                    || {
                        Self::invalid(
                            db,
                            InvalidCause::ConstTyMismatch {
                                expected: ty,
                                given: self.ty(db),
                            },
                        )
                    },
                    |value| const_ty_from_sem_const(db, value),
                );
            }
            ConstTyData::Computation {
                description,
                source,
            } => {
                if ty.invalid_cause(db).is_some() {
                    return Self::new(db, ConstTyData::Invalid(ty));
                }
                let Some(description) = description.as_ref().clone().with_ty(db, ty) else {
                    return Self::invalid(
                        db,
                        InvalidCause::ConstTyMismatch {
                            expected: ty,
                            given: self.ty(db),
                        },
                    );
                };
                ConstTyData::Computation {
                    description: Box::new(description),
                    source: *source,
                }
            }
            ConstTyData::Invalid(_) => ConstTyData::Invalid(ty),
            ConstTyData::Abstract(expr, _) => ConstTyData::Abstract(*expr, ty),
            ConstTyData::UnEvaluated {
                body,
                template_ty,
                const_def,
                capture,
                policy,
                ..
            } => ConstTyData::UnEvaluated {
                body: *body,
                ty: Some(ty),
                template_ty: template_ty.or(Some(ty)),
                const_def: *const_def,
                capture: capture.clone(),
                policy: *policy,
            },
        };

        Self::new(db, data)
    }
}

#[derive(Debug, Clone, PartialEq, Eq, Hash, salsa::SalsaValue)]
pub enum ConstCaptureEnv<'db> {
    Empty,
    Identity(ConstCaptureDomain<'db>),
    Bound(CompleteSubst<'db>),
}

/// A structural capture description. It can be recorded while the full
/// callable slot plan is still being discovered, then materialized later.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash, salsa::SalsaValue)]
pub struct ConstCaptureDomain<'db> {
    owner: GenericParamOwner<'db>,
    basis: ParamBasis,
    before: Option<SourceParamIndex>,
}

impl<'db> ConstCaptureDomain<'db> {
    pub(super) fn owner(self) -> GenericParamOwner<'db> {
        self.owner
    }

    pub(super) fn is_default(self) -> bool {
        self.before.is_some()
    }

    fn full(owner: GenericParamOwner<'db>, basis: ParamBasis) -> Self {
        Self {
            owner,
            basis,
            before: None,
        }
    }

    fn before(owner: GenericParamOwner<'db>, basis: ParamBasis, index: SourceParamIndex) -> Self {
        Self {
            owner,
            basis,
            before: Some(index),
        }
    }

    /// The parameters `body` can read: those before the default it is written
    /// in, or else all of its owner's. Lowering a bound asks this for the
    /// bound's const bodies, so it depends only on the body's source position,
    /// and the bounds a body assumes are derived from it.
    fn of_body(db: &'db dyn HirAnalysisDb, body: Body<'db>) -> Option<Self> {
        let owner = lexical_const_body_owner(db, body)?;
        Some(match default_param_of_body(db, owner, body) {
            Some(index) => Self::before(owner, ParamBasis::Full, index),
            None => Self::full(owner, ParamBasis::Full),
        })
    }

    fn materialize(self, db: &'db dyn HirAnalysisDb) -> ParamDomainId<'db> {
        let schema = param_schema(db, self.owner, self.basis);
        self.before.map_or_else(
            || ParamDomainId::full(db, schema),
            |index| {
                schema
                    .allowed_default_dependencies(db, index)
                    .expect("capture prefix must name a source parameter")
            },
        )
    }

    /// Whether the captured domain has any formals, which an identity
    /// capture reads without spelling them.
    pub(crate) fn has_formals(self, db: &'db dyn HirAnalysisDb) -> bool {
        self.materialize(db).len(db) != 0
    }

    pub(crate) fn body_mentions_formal(
        self,
        db: &'db dyn HirAnalysisDb,
        body: Body<'db>,
        expected: Option<TyId<'db>>,
        formal: TyId<'db>,
    ) -> bool {
        let domain = self.materialize(db);
        let schema = domain.schema(db);
        let Some(key) = schema.original_key(db, formal) else {
            return false;
        };
        if domain.position_for(db, key).is_none() {
            return false;
        }
        expected
            .and_then(|expected| {
                super::generic_defaults::const_body_parameter_dependencies(
                    db, body, expected, self.owner, None,
                )
                .as_ref()
            })
            .is_none_or(|keys| keys.contains(&key))
    }

    pub(crate) fn bind_written(
        self,
        db: &'db dyn HirAnalysisDb,
        mut value: impl FnMut(ParamKey<'db>) -> Option<TyId<'db>>,
    ) -> Result<ConstCaptureEnv<'db>, ParamKey<'db>> {
        let domain = self.materialize(db);
        let schema = domain.schema(db);
        let values = domain
            .slots(db)
            .map(|slot| {
                let key = schema.key_at(db, slot).expect("capture slot has a key");
                value(key).ok_or(key)
            })
            .collect::<Result<Vec<_>, _>>()?;
        Ok(ConstCaptureEnv::Bound(
            CompleteSubst::new(domain, db, values).expect("complete written capture"),
        ))
    }
}

impl<'db> ConstCaptureEnv<'db> {
    /// Binds an identity capture's keys through `subst`, matching parameters
    /// by logical key exactly as `substitute_complete` does: keys outside the
    /// substitution's schema stay at their identity formals, while a key in
    /// that schema without a value is a missing argument. Returns `None` when
    /// no key is affected.
    pub(crate) fn bind_identity_with(
        &self,
        db: &'db dyn HirAnalysisDb,
        subst: &CompleteSubst<'db>,
    ) -> Option<Result<Self, SubstError<'db>>> {
        let Self::Identity(_) = self else {
            return None;
        };
        let identity = self.complete(db)?;
        let domain = identity.domain();
        let subst_domain = subst.domain();
        let subst_schema = subst_domain.schema(db);
        if domain.schema(db) == subst_schema
            && domain.start(db) == 0
            && subst_domain.start(db) > 0
            && domain.len(db) >= subst_domain.start(db)
        {
            let target_start = subst_domain.start(db);
            let bound_domain = ParamDomainId::range(
                db,
                domain.schema(db),
                target_start,
                domain.len(db) - target_start,
            );
            let values = bound_domain
                .slots(db)
                .map(|slot| {
                    let key = domain
                        .schema(db)
                        .key_at(db, slot)
                        .expect("capture slot has a key");
                    subst.get(db, key).ok_or(SubstError::MissingArgument {
                        domain: subst_domain,
                        key,
                    })
                })
                .collect::<Result<Vec<_>, _>>();
            return Some(values.map(|values| {
                Self::from_subst(
                    db,
                    CompleteSubst::new(bound_domain, db, values).expect("explicit capture domain"),
                )
            }));
        }
        let mut affected = false;
        let values = domain
            .slots(db)
            .zip(identity.values())
            .map(|(slot, &formal)| {
                let key = domain
                    .schema(db)
                    .key_at(db, slot)
                    .expect("capture slot has a key");
                if let Some(value) = subst.get(db, key) {
                    affected = true;
                    Ok(value)
                } else if subst_schema.slot_for(db, key).is_some() {
                    Err(SubstError::MissingArgument {
                        domain: subst_domain,
                        key,
                    })
                } else {
                    Ok(formal)
                }
            })
            .collect::<Result<Vec<_>, _>>();
        match values {
            Ok(_) if !affected => None,
            Ok(values) => Some(Ok(Self::from_subst(
                db,
                CompleteSubst::new(domain, db, values).expect("identity capture domain"),
            ))),
            Err(error) => Some(Err(error)),
        }
    }

    /// The capture `subst` describes. A substitution that maps its domain to
    /// the declared formals is that domain's identity, so both spellings of
    /// one environment intern as the same type.
    pub(crate) fn from_subst(db: &'db dyn HirAnalysisDb, subst: CompleteSubst<'db>) -> Self {
        let domain = subst.domain();
        if domain.start(db) == 0
            && subst
                .values()
                .iter()
                .all(|value| value.as_generic_param(db).is_some())
        {
            let schema = domain.schema(db);
            let before = if domain.len(db) == schema.keys(db).len() {
                Some(None)
            } else {
                schema
                    .default_dependency_index(db, domain.len(db))
                    .map(Some)
            };
            if let Some(before) = before {
                let identity = Self::Identity(ConstCaptureDomain {
                    owner: schema.owner(db),
                    basis: schema.basis(db),
                    before,
                });
                if identity.complete(db).as_ref() == Some(&subst) {
                    return identity;
                }
            }
        }
        Self::Bound(subst)
    }

    pub(crate) fn identity_for_body(db: &'db dyn HirAnalysisDb, body: Body<'db>) -> Self {
        ConstCaptureDomain::of_body(db, body).map_or(Self::Empty, Self::Identity)
    }

    pub(crate) fn bound(
        db: &'db dyn HirAnalysisDb,
        owner: GenericParamOwner<'db>,
        before: Option<SourceParamIndex>,
        values: Vec<TyId<'db>>,
    ) -> Self {
        let domain = ConstCaptureDomain {
            owner,
            basis: ParamBasis::Full,
            before,
        };
        Self::from_subst(
            db,
            CompleteSubst::new(domain.materialize(db), db, values).expect("complete const capture"),
        )
    }

    pub fn complete(&self, db: &'db dyn HirAnalysisDb) -> Option<CompleteSubst<'db>> {
        match self {
            Self::Empty => None,
            Self::Bound(subst) => Some(subst.clone()),
            Self::Identity(plan) => {
                let domain = plan.materialize(db);
                let schema = domain.schema(db);
                let values: Vec<_> = domain
                    .slots(db)
                    .map(|slot| {
                        schema
                            .declared_formal_at(db, slot)
                            .expect("capture slot has a formal")
                    })
                    .collect();
                // A cycle still discovering the owner's parameters hands out
                // invalid formals until they settle. Until then the capture
                // has no substitution, and its body is read in its own
                // coordinates.
                if values
                    .iter()
                    .any(|formal| matches!(formal.data(db), TyData::Invalid(_)))
                {
                    return None;
                }
                Some(CompleteSubst::new(domain, db, values).expect("identity capture domain"))
            }
        }
    }

    /// Interprets `value`, written in the capture's declaration coordinates,
    /// under this capture environment.
    pub(crate) fn specialize<T: TyFoldable<'db>>(&self, db: &'db dyn HirAnalysisDb, value: T) -> T {
        match self.complete(db) {
            Some(subst) => super::subst::substitute_complete(db, value, &subst)
                .expect("capture covers its declaration domain"),
            None => value,
        }
    }

    /// Projects `assumptions` to the parameters covered by this capture
    /// environment before specializing them. Explicit-only captures of
    /// self-free trait defaults omit `Self`, so supertrait predicates on `Self`
    /// must be dropped before substitution.
    pub(crate) fn specialize_assumptions_with_observations(
        &self,
        db: &'db dyn HirAnalysisDb,
        assumptions: PredicateListId<'db>,
    ) -> (
        PredicateListId<'db>,
        crate::analysis::semantic::access::trust::EvalObservations<'db>,
    ) {
        match self.complete(db) {
            Some(subst) => {
                let (projected, obs) =
                    project_assumptions_with_observations(db, assumptions, &subst);
                let specialized = super::subst::substitute_complete(db, projected, &subst)
                    .expect("projected assumptions are covered by capture domain");
                (specialized, obs)
            }
            None => (
                assumptions,
                crate::analysis::semantic::access::trust::EvalObservations::EMPTY,
            ),
        }
    }

    /// The semantic substitution a captured body is evaluated under.
    pub(crate) fn generic_subst(&self, db: &'db dyn HirAnalysisDb) -> GenericSubst<'db> {
        // An identity capture of formals that a cycle has not settled yet is not
        // recorded: they stand for answers still to come.
        self.complete(db)
            .filter(|subst| {
                !matches!(self, Self::Identity(_))
                    || !subst.values().iter().any(|formal| {
                        matches!(formal.data(db), TyData::ConstTy(ct)
                            if ct.ty(db).invalid_cause(db) == Some(InvalidCause::CycleRecovery))
                    })
            })
            .map_or_else(
                || GenericSubst::none(db),
                |subst| {
                    // A self-free trait default captures only explicit arguments.
                    // CTFE instantiates the entire declaration template, including
                    // its signature and predicates like Self: Marker. Keep omitted
                    // leading formals symbolic there without capturing a subject.
                    GenericSubst::complete(db, subst.with_leading_formals(db))
                },
            )
    }

    /// Folds a bound capture's range values. Identity captures keep their
    /// symbolic domain; `bind_identity_with` is the only way to bind them.
    pub(crate) fn fold_ranges<F>(&self, db: &'db dyn HirAnalysisDb, folder: &mut F) -> Self
    where
        F: TyFolder<'db>,
    {
        match self {
            Self::Bound(subst) => {
                Self::from_subst(db, subst.map_values(|value| folder.fold_ty(db, value)))
            }
            Self::Empty | Self::Identity(_) => self.clone(),
        }
    }
}

pub(crate) fn lexical_const_body_owner<'db>(
    db: &'db dyn HirAnalysisDb,
    body: Body<'db>,
) -> Option<GenericParamOwner<'db>> {
    let mut item = body.scope().parent_item(db)?;
    while let ItemKind::Body(parent) = item {
        item = parent.scope().parent_item(db)?;
    }
    GenericParamOwner::from_item_opt(item)
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub enum UnevaluatedConstPolicy {
    Evaluate,
    Preserve,
    DeferValidation,
}

impl UnevaluatedConstPolicy {
    pub(crate) fn preserves_metadata(self) -> bool {
        !matches!(self, Self::Evaluate)
    }
}

#[derive(Debug, Clone, PartialEq, Eq, Hash, salsa::SalsaValue)]
pub enum ConstTyData<'db> {
    TyVar(TyVar<'db>, TyId<'db>),
    TyParam(TyParam<'db>, TyId<'db>),
    Value(VerifiedConstValueId<'db>),
    Description(SemConstId<'db>),
    Invalid(TyId<'db>),
    Abstract(ConstExprId<'db>, TyId<'db>),
    /// A stored source occurrence retains the common description and diagnostic
    /// context. Identity comparison projects its canonical term without making
    /// the original occurrence lose its required evaluation.
    Computation {
        description: Box<ConstDesc<'db>>,
        source: SemanticInstanceKey<'db>,
    },
    UnEvaluated {
        body: Body<'db>,
        ty: Option<TyId<'db>>,
        template_ty: Option<TyId<'db>>,
        const_def: Option<Const<'db>>,
        capture: ConstCaptureEnv<'db>,
        policy: UnevaluatedConstPolicy,
    },
}

#[cfg(test)]
mod tests {
    use camino::Utf8PathBuf;
    use common::file::File;

    use super::*;
    use crate::{
        analysis::semantic::{
            bool_const, identity_semantic_instance_key, int_const, sem_const_from_ty, tuple_const,
        },
        analysis::ty::{
            generic_defaults::{GenericDefault, generic_default},
            ty_def::PrimTy,
        },
        test_db::{HirAnalysisTestDb, find_func},
    };

    struct ReplaceConst<'db> {
        from: TyId<'db>,
        to: TyId<'db>,
    }

    impl<'db> TyFolder<'db> for ReplaceConst<'db> {
        fn fold_ty(&mut self, db: &'db dyn HirAnalysisDb, ty: TyId<'db>) -> TyId<'db> {
            if ty == self.from {
                self.to
            } else {
                ty.super_fold_with(db, self)
            }
        }
    }

    /// A `ty` const parameter of a stand-alone module: a constant only
    /// specialization knows.
    fn const_param<'db>(db: &'db HirAnalysisTestDb, file: File, ty: TyId<'db>) -> ConstTyId<'db> {
        let (module, _) = db.top_mod(file);
        let name = IdentId::new(db, "N".to_string());
        let param = TyParam::normal_param(name, 0, Kind::Star, module.scope(), Some(0));
        ConstTyId::new(db, ConstTyData::TyParam(param, ty))
    }

    #[test]
    fn retained_const_contexts_rebase_without_erasing_invocation_evidence() {
        let mut db = HirAnalysisTestDb::default();
        let file = db.new_stand_alone(
            "retained_const_contexts.fe".into(),
            "trait Gate {}\nconst fn value<T: Gate>() -> usize { 0 }",
        );
        let (module, _) = db.top_mod(file);
        db.assert_no_diags(module);
        let func = find_func(&db, module, "value");
        let identity = identity_semantic_instance_key(&db, BodyOwner::Func(func, None));
        let assumptions = func.assumptions(&db);
        let witnesses = assumptions.list(&db).clone();
        let key = SemanticInstanceKey::new(
            &db,
            identity.owner(&db),
            identity.subst(&db),
            identity.effect_providers(&db),
            ImplEnv::new(&db, func.scope(), assumptions, witnesses.clone()),
            EvidenceList::none(&db),
        );
        let term = TyId::const_ty(
            &db,
            ConstTyId::new(
                &db,
                ConstTyData::Abstract(
                    ConstExprId::new(
                        &db,
                        ConstExpr::Invocation(ConstInvocation {
                            key,
                            args: Vec::new(),
                        }),
                    ),
                    TyId::new(&db, TyData::TyBase(TyBase::Prim(PrimTy::Usize))),
                ),
            ),
        );
        let folded = term.fold_with(&db, &mut RebaseConstUseEnv::Identity);
        assert_eq!(
            folded, term,
            "an invocation's evidence determines its value identity"
        );
        let context = RebaseConstUseEnv::Identity.fold_const_context_key(&db, key);
        assert!(context.impl_env(&db).assumptions(&db).is_empty(&db));
        assert_eq!(context.owner(&db), key.owner(&db));
        assert_eq!(context.subst(&db), key.subst(&db));
        assert_eq!(context.impl_env(&db).witnesses(&db), &witnesses);
        let stored = RebaseConstUseEnv::stored(&db, assumptions.list(&db).iter().copied())
            .fold_const_context_key(&db, key);
        assert_eq!(stored.impl_env(&db).assumptions(&db), assumptions);
        assert_eq!(stored.impl_env(&db).witnesses(&db), &witnesses);
        let empty = SemanticInstanceKey::new(
            &db,
            key.owner(&db),
            key.subst(&db),
            key.effect_providers(&db),
            ImplEnv::new(
                &db,
                func.scope(),
                PredicateListId::empty_list(&db),
                witnesses,
            ),
            EvidenceList::none(&db),
        );
        let folded = RebaseConstUseEnv::stored(&db, assumptions.list(&db).iter().copied())
            .fold_const_context_key(&db, empty);
        assert_eq!(
            folded, empty,
            "an empty context must not acquire sibling bounds"
        );
    }

    #[test]
    fn signed_constant_type_round_trip_preserves_value() {
        let db = HirAnalysisTestDb::default();
        let ty = TyId::new(&db, TyData::TyBase(TyBase::Prim(PrimTy::I8)));
        let value = int_const(&db, ty, BigInt::from(-1));
        let frozen = const_ty_from_sem_const(&db, value);
        let thawed = sem_const_from_ty(&db, TyId::const_ty(&db, frozen));
        assert_eq!(thawed, Some(value));
    }

    #[test]
    fn dependent_constant_type_round_trip_preserves_term_and_nested_description() {
        let mut db = HirAnalysisTestDb::default();
        let file = db.new_stand_alone(Utf8PathBuf::from("dependent_round_trip.fe"), "");
        let ty = TyId::u8(&db);
        let param = const_param(&db, file, ty);
        let dependent = sem_const_from_ty(&db, TyId::const_ty(&db, param)).unwrap();
        assert_eq!(const_ty_from_sem_const(&db, dependent), param);

        let tuple_ty = TyId::tuple_with_elems(&db, &[ty, ty]);
        let description = tuple_const(
            &db,
            tuple_ty,
            vec![int_const(&db, ty, BigInt::from(7)), dependent].into_boxed_slice(),
        );
        let stored = const_ty_from_sem_const(&db, description);
        assert!(
            matches!(stored.data(&db), ConstTyData::Description(value) if *value == description)
        );
        assert_eq!(
            sem_const_from_ty(&db, TyId::const_ty(&db, stored)),
            Some(description)
        );
        assert_eq!(stored.swap_ty(&db, tuple_ty), stored);
        let array_ty = TyId::array_with_len(&db, ty, 2);
        assert!(matches!(
            stored.swap_ty(&db, array_ty).data(&db),
            ConstTyData::Invalid(..)
        ));

        let malformed = tuple_const(
            &db,
            tuple_ty,
            vec![bool_const(&db, true), dependent].into_boxed_slice(),
        );
        assert!(matches!(
            const_ty_from_sem_const(&db, malformed).data(&db),
            ConstTyData::Invalid(..)
        ));
    }

    #[test]
    fn specializing_nested_description_produces_verified_value() {
        let mut db = HirAnalysisTestDb::default();
        let file = db.new_stand_alone(Utf8PathBuf::from("nested_description.fe"), "");
        let ty = TyId::u8(&db);
        let param_ty = TyId::const_ty(&db, const_param(&db, file, ty));
        let dependent = sem_const_from_ty(&db, param_ty).unwrap();
        let first = int_const(&db, ty, BigInt::from(7));
        let tuple_ty = TyId::tuple_with_elems(&db, &[ty, ty]);
        let symbolic = const_ty_from_sem_const(
            &db,
            tuple_const(&db, tuple_ty, vec![first, dependent].into_boxed_slice()),
        );
        let replacement = ConstTyId::integer(&db, ty, BigInt::from(9));
        let folded = TyId::const_ty(&db, symbolic).fold_with(
            &db,
            &mut ReplaceConst {
                from: param_ty,
                to: TyId::const_ty(&db, replacement),
            },
        );
        let TyData::ConstTy(folded) = folded.data(&db) else {
            panic!("specialization must preserve a constant type");
        };
        assert!(matches!(folded.data(&db), ConstTyData::Value(..)));
        assert_eq!(
            sem_const_from_ty(&db, TyId::const_ty(&db, *folded)),
            Some(tuple_const(
                &db,
                tuple_ty,
                vec![first, int_const(&db, ty, BigInt::from(9))].into_boxed_slice(),
            ))
        );
    }

    #[test]
    fn opaque_formal_does_not_hide_an_identity_capture() {
        let mut db = HirAnalysisTestDb::default();
        let file = db.new_stand_alone(
            Utf8PathBuf::from("opaque_capture.fe"),
            "struct Wrap<T> { value: T }\nfn one<const N: usize = 1>() {}",
        );
        let (module, _) = db.top_mod(file);
        db.assert_no_diags(module);
        let func = find_func(&db, module, "one");
        let GenericDefault::Const { value: body, .. } = generic_default(&db, func.into(), 0)
            .as_ref()
            .unwrap()
            .as_ref()
            .unwrap()
        else {
            panic!("expected const expression default")
        };
        let owner = module
            .children_non_nested(&db)
            .find_map(|item| match item {
                crate::hir_def::ItemKind::Struct(s) => Some(s),
                _ => None,
            })
            .unwrap();
        let formal =
            crate::analysis::ty::ty_lower::collect_generic_params(&db, owner.into()).params(&db)[0];
        assert!(!ty_is_fully_ground(&db, formal));
        assert!(reflection_ground(&db, formal));
        let array = TyId::array(&db, formal);
        let expected = array.applicable_ty(&db).unwrap().const_ty.unwrap();
        let length = TyId::const_ty(
            &db,
            ConstTyId::new(
                &db,
                ConstTyData::UnEvaluated {
                    body: *body,
                    ty: Some(expected),
                    template_ty: Some(expected),
                    const_def: None,
                    capture: ConstCaptureEnv::Identity(ConstCaptureDomain::full(
                        owner.into(),
                        ParamBasis::Full,
                    )),
                    policy: UnevaluatedConstPolicy::Evaluate,
                },
            ),
        );
        let raw = TyId::app_structural(&db, array, length);
        assert!(!reflection_ground(&db, raw));
    }

    #[test]
    fn stored_canonicalization_preserves_unevaluated_application() {
        let mut db = HirAnalysisTestDb::default();
        let file = db.new_stand_alone(
            Utf8PathBuf::from("stored_canonicalization.fe"),
            "fn one<const N: usize = 1>() {}",
        );
        let (module, _) = db.top_mod(file);
        db.assert_no_diags(module);
        let func = find_func(&db, module, "one");
        let GenericDefault::Const { value: body, .. } = generic_default(&db, func.into(), 0)
            .as_ref()
            .unwrap()
            .as_ref()
            .unwrap()
        else {
            panic!("expected const expression default")
        };
        let array = TyId::array(&db, TyId::u8(&db));
        let expected = array.applicable_ty(&db).unwrap().const_ty.unwrap();
        let length = TyId::const_ty(
            &db,
            ConstTyId::new(
                &db,
                ConstTyData::UnEvaluated {
                    body: *body,
                    ty: Some(expected),
                    template_ty: Some(expected),
                    const_def: None,
                    capture: ConstCaptureEnv::Empty,
                    policy: UnevaluatedConstPolicy::Evaluate,
                },
            ),
        );
        let raw = TyId::app_structural(&db, array, length);
        let stored = canonicalize_ty_for_mode(
            &db,
            raw,
            ConstCanonEnv::new(func.scope(), PredicateListId::empty_list(&db), None),
            ConstCanonMode::Stored,
        );
        assert_eq!(stored, raw);
    }

    #[test]
    fn source_capture_binds_by_key_across_hidden_full_slots() {
        let mut db = HirAnalysisTestDb::default();
        let file = db.new_stand_alone(
            Utf8PathBuf::from("source_capture_full_slots.fe"),
            "trait K {}\ntrait T<X> { fn f<Y>(_ extra: Y) uses (k: K) {} }",
        );
        let (module, _) = db.top_mod(file);
        db.assert_no_diags(module);
        let func = module
            .all_funcs(&db)
            .iter()
            .copied()
            .find(|func| {
                func.name(&db)
                    .to_opt()
                    .is_some_and(|name| name.data(&db) == "f")
            })
            .expect("missing trait method");
        let source = param_schema(&db, func.into(), ParamBasis::Source);
        let full = param_schema(&db, func.into(), ParamBasis::Full);
        assert!(full.keys(&db).len() > source.keys(&db).len());
        let own_key = source.source_key(&db, SourceParamIndex(0)).unwrap();
        let domain = ParamDomainId::full(&db, full);
        let values = domain
            .slots(&db)
            .map(|slot| {
                if full.key_at(&db, slot) == Some(own_key) {
                    TyId::bool(&db)
                } else {
                    full.formal_at(&db, slot).unwrap()
                }
            })
            .collect();
        let subst = CompleteSubst::new(domain, &db, values).unwrap();
        let source_formal = source
            .formal_at(&db, source.slot_for(&db, own_key).unwrap())
            .unwrap();
        let full_formal = full
            .formal_at(&db, full.slot_for(&db, own_key).unwrap())
            .unwrap();
        assert_ne!(source_formal, full_formal);
        let capture =
            ConstCaptureEnv::Identity(ConstCaptureDomain::full(func.into(), ParamBasis::Source));
        let bound = capture.bind_identity_with(&db, &subst).unwrap().unwrap();
        let ConstCaptureEnv::Bound(bound) = bound else {
            panic!("expected bound capture")
        };
        assert_eq!(bound.domain().schema(&db), source);
        assert_eq!(bound.get(&db, own_key), Some(TyId::bool(&db)));
    }

    #[test]
    fn identity_capture_binds_inherited_keys_through_a_child_schema() {
        let mut db = HirAnalysisTestDb::default();
        let file = db.new_stand_alone(
            Utf8PathBuf::from("identity_capture_keys.fe"),
            "struct S<const N: usize> {}\nimpl<const N: usize> S<N> { fn f<const M: usize>() {} }\nfn g<X, Y>() {}",
        );
        let (module, _) = db.top_mod(file);
        db.assert_no_diags(module);
        let impl_ = module.all_impls(&db)[0];
        let method = module
            .all_funcs(&db)
            .iter()
            .copied()
            .find(|func| {
                func.name(&db)
                    .to_opt()
                    .is_some_and(|name| name.data(&db) == "f")
            })
            .expect("missing impl method");
        let foreign = find_func(&db, module, "g");
        let capture =
            ConstCaptureEnv::Identity(ConstCaptureDomain::full(impl_.into(), ParamBasis::Full));
        let [n, m] =
            [2, 3].map(|len| TyId::array_with_len(&db, TyId::u8(&db), len).generic_args(&db)[1]);
        let method_subst = CompleteSubst::new(
            ParamDomainId::full(&db, param_schema(&db, method.into(), ParamBasis::Full)),
            &db,
            vec![n, m],
        )
        .unwrap();
        let foreign_subst = CompleteSubst::new(
            ParamDomainId::full(&db, param_schema(&db, foreign.into(), ParamBasis::Full)),
            &db,
            vec![n, m],
        )
        .unwrap();

        let Some(Ok(ConstCaptureEnv::Bound(bound))) =
            capture.bind_identity_with(&db, &method_subst)
        else {
            panic!("method schema must bind the inherited impl key")
        };
        assert_eq!(bound.values(), &[n]);
        assert!(capture.bind_identity_with(&db, &foreign_subst).is_none());
    }
}
