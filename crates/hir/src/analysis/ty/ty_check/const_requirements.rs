//! Const declaration requirements are discharged after inference, for every body
//! owner. Concrete discharge uses ordinary CTFE. A use whose arguments mention
//! the caller's parameters is evaluated under the caller's assumptions first;
//! when that is blocked on the parameters, symbolic forwarding compares
//! resolved, typed expressions after substitution, without evaluating
//! unknown parameters or assuming the obligation being checked.
use super::*;
use crate::analysis::name_resolution::Tier;
use crate::analysis::name_resolution::{
    TypePosition,
    method_selection::{MethodCandidate, select_method_candidate},
    resolve_path_with_minter,
};
use crate::analysis::ty::canonical::Canonicalized;
use crate::analysis::ty::trait_resolution::{constraint::collect_constraints, mentions_ty};
use crate::analysis::ty::{
    const_ty::ConstBodyLowering,
    subst::substitute_complete,
    ty_lower::{CompleteSubst, SubstError, lower_hir_ty_with_resolutions, lower_type_alias},
};
use crate::hir_def::{GenericArg, GenericArgListId, ItemKind, UnOp, scope_graph::ScopeId};
use crate::semantic::{constraints_for, param_env};

#[derive(Debug, Clone, PartialEq, Eq)]
struct PredicateKey<'db> {
    ty: TyId<'db>,
    operation: Option<Callable<'db>>,
    /// The built-in operation of an operator on primitive operands, which
    /// says whether its arithmetic is checked.
    builtin: Option<BuiltinOp>,
    term: PredicateTerm<'db>,
}

#[derive(Debug, Clone, PartialEq, Eq)]
enum PredicateTerm<'db> {
    Literal(LitKind<'db>),
    TypeConst(TyId<'db>),
    Const(Const<'db>),
    TraitConst(TraitInstId<'db>, crate::hir_def::IdentId<'db>),
    InherentConst(
        crate::hir_def::Impl<'db>,
        TyId<'db>,
        crate::hir_def::IdentId<'db>,
    ),
    Binary(BinOp, Box<PredicateKey<'db>>, Box<PredicateKey<'db>>),
    Unary(UnOp, Box<PredicateKey<'db>>),
    Cast(Box<PredicateKey<'db>>),
    Call(Vec<PredicateKey<'db>>),
}

// A declaration's full parameter schema also resolves the parameters that
// lexical lookup keeps owned by an enclosing impl, so one simultaneous
// substitution instantiates a method's requirement with its callable arguments.
fn requirement_subst<'db>(
    db: &'db dyn HirAnalysisDb,
    declaration: WhereClauseOwner<'db>,
    args: &[TyId<'db>],
) -> Result<CompleteSubst<'db>, SubstError<'db>> {
    CompleteSubst::for_owner(db, declaration.into(), args.to_vec())
}

// Arguments inferred in a method body can mention its impl's parameters as the
// impl owns them. Rebase them onto the method's own formals, which is how the
// caller's premises are instantiated, so both sides compare in one basis. A
// rebase that fails is an error, as an instantiation that fails is
// (`requirement_subst`): comparing in two bases could match the wrong premise
// or miss the right one.
fn caller_args<'db>(
    db: &'db dyn HirAnalysisDb,
    caller: GenericParamOwner<'db>,
    args: Vec<TyId<'db>>,
) -> Result<Vec<TyId<'db>>, SubstError<'db>> {
    let identity = collect_generic_params(db, caller).params(db).to_vec();
    let subst = CompleteSubst::for_owner(db, caller, identity)?;
    substitute_complete(db, args, &subst)
}

/// The forwardable form of a predicate's expression, instantiated with
/// `subst`, or `None` for an expression that cannot be forwarded. A
/// substitution that fails is an error, not an expression that cannot be
/// forwarded: it would report the wrong failure, or keep a premise from
/// matching.
fn predicate_key<'db>(
    db: &'db dyn HirAnalysisDb,
    predicate: Body<'db>,
    typed: &TypedBody<'db>,
    subst: &CompleteSubst<'db>,
) -> Result<Option<PredicateKey<'db>>, SubstError<'db>> {
    PredicateKeyBuilder {
        db,
        body: predicate,
        typed,
        subst,
    }
    .key(predicate.expr(db))
}

/// What building a predicate's key needs at every node of its expression.
struct PredicateKeyBuilder<'a, 'db> {
    db: &'db dyn HirAnalysisDb,
    body: Body<'db>,
    typed: &'a TypedBody<'db>,
    subst: &'a CompleteSubst<'db>,
}

impl<'db> PredicateKeyBuilder<'_, 'db> {
    fn instantiate<T>(&self, value: T) -> Result<T, SubstError<'db>>
    where
        T: TyFoldable<'db>,
    {
        substitute_complete(self.db, value, self.subst)
    }

    fn key(&self, expr: ExprId) -> Result<Option<PredicateKey<'db>>, SubstError<'db>> {
        let (db, typed) = (self.db, self.typed);
        let Some(data) = expr.data(db, self.body).borrowed().to_opt() else {
            return Ok(None);
        };
        let callable = typed.callable_expr(expr);
        let term = match data {
            Expr::Lit(lit) => PredicateTerm::Literal(*lit),
            Expr::Path(_) => {
                if let Some(ValuePathRef::TypeConst(ty)) = typed.value_path_ref(expr) {
                    PredicateTerm::TypeConst(self.instantiate(ty)?)
                } else {
                    // A reference's lookup scope is provenance, not its identity.
                    // Keep the resolved declaration and substituted receiver/goal.
                    match typed.expr_const_ref(expr) {
                        None => return Ok(None),
                        Some(ConstRef::Const(constant)) => PredicateTerm::Const(constant),
                        Some(ConstRef::TraitConst {
                            use_: reference, ..
                        }) => PredicateTerm::TraitConst(
                            self.instantiate(reference.inst())?,
                            reference.name(),
                        ),
                        Some(ConstRef::InherentConst {
                            use_: reference, ..
                        }) => PredicateTerm::InherentConst(
                            reference.impl_(),
                            self.instantiate(reference.receiver_ty())?,
                            reference.name(),
                        ),
                    }
                }
            }
            Expr::Bin(lhs, rhs, op) => {
                let (Some(lhs), Some(rhs)) = (self.key(*lhs)?, self.key(*rhs)?) else {
                    return Ok(None);
                };
                PredicateTerm::Binary(*op, Box::new(lhs), Box::new(rhs))
            }
            Expr::Un(value, op) => {
                let Some(value) = self.key(*value)? else {
                    return Ok(None);
                };
                PredicateTerm::Unary(*op, Box::new(value))
            }
            Expr::Cast(value, _) => {
                let Some(value) = self.key(*value)? else {
                    return Ok(None);
                };
                PredicateTerm::Cast(Box::new(value))
            }
            Expr::Call(_, call_args) => {
                if callable.is_none() {
                    return Ok(None);
                }
                let args = call_args
                    .iter()
                    .map(|arg| self.key(arg.expr))
                    .collect::<Result<Option<_>, _>>()?;
                let Some(args) = args else {
                    return Ok(None);
                };
                PredicateTerm::Call(args)
            }
            _ => return Ok(None),
        };
        Ok(Some(PredicateKey {
            ty: self.instantiate(typed.expr_ty(db, expr))?,
            operation: callable
                .map(|callable| self.instantiate(callable.clone()))
                .transpose()?,
            builtin: typed.builtin_op(expr),
            term,
        }))
    }
}

/// The generic parameters that a predicate's expression mentions, each
/// once, as types. The ambient trait assumptions it is checked under are not
/// dependencies of the expression, so their parameters are left out.
#[salsa::tracked]
fn predicate_params<'db>(db: &'db dyn HirAnalysisDb, predicate: Body<'db>) -> Vec<TyId<'db>> {
    use crate::analysis::ty::visitor::walk_ty;
    struct Params<'db> {
        db: &'db dyn HirAnalysisDb,
        found: Vec<TyId<'db>>,
    }
    impl<'db> TyVisitor<'db> for Params<'db> {
        fn db(&self) -> &'db dyn HirAnalysisDb {
            self.db
        }

        fn visit_ty(&mut self, ty: TyId<'db>) {
            let is_param = match ty.data(self.db) {
                TyData::TyParam(_) => true,
                TyData::ConstTy(const_ty) => {
                    matches!(const_ty.data(self.db), ConstTyData::TyParam(..))
                }
                _ => false,
            };
            if is_param && !self.found.contains(&ty) {
                self.found.push(ty);
            }
            walk_ty(self, ty);
        }
    }
    let mut params = Params {
        db,
        found: Vec::new(),
    };
    infer_body(db, BodyOwner::const_predicate(db, predicate))
        .1
        .visit_body_types(&mut params);
    params.found
}

/// Why a const requirement does not hold at a use. Discharge decides it, and
/// the use's diagnostic renders it.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash, SalsaValue)]
pub enum RequirementFailure {
    /// The condition evaluated to `false`.
    False,
    /// The requirement depends on itself.
    Recursive,
    /// Compile-time evaluation of the condition stopped.
    Evaluation(EvaluationStop),
    /// The condition is ill-formed, or its evaluation gave no `bool`.
    NotEstablished,
    /// The condition could not be instantiated with the use's arguments.
    NotInstantiable,
    /// A generic use states no identical condition.
    NoMatchingPremise,
    /// A generic use cannot forward the condition's expression.
    NotForwardable,
    /// A record with conditions that is not fully applied.
    PartiallyAppliedRecord,
    /// An enum with conditions that is not fully applied.
    PartiallyAppliedEnum,
}

/// Why compile-time evaluation of a condition stopped.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash, SalsaValue)]
pub enum EvaluationStop {
    DivisionByZero,
    Overflow,
    StepLimit,
    RecursionLimit,
    RecursiveConst,
}

impl RequirementFailure {
    fn from_evaluation(cause: &InvalidCause<'_>) -> Self {
        Self::Evaluation(match cause {
            InvalidCause::ConstEvalDivisionByZero { .. } => EvaluationStop::DivisionByZero,
            InvalidCause::ConstEvalArithmeticOverflow { .. } => EvaluationStop::Overflow,
            InvalidCause::ConstEvalStepLimitExceeded { .. } => EvaluationStop::StepLimit,
            InvalidCause::ConstEvalRecursionLimitExceeded { .. } => EvaluationStop::RecursionLimit,
            InvalidCause::ConstEvalRecursiveConst { .. } => EvaluationStop::RecursiveConst,
            _ => return Self::NotEstablished,
        })
    }
}

/// Whether a use's const requirement holds.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash, SalsaValue)]
pub(super) enum Discharge {
    Holds,
    Fails(RequirementFailure),
}

#[derive(Debug, Clone, PartialEq, Eq, SalsaValue)]
pub(super) struct DischargedRequirement {
    pub(super) outcome: Discharge,
    pub(super) demands: GenerationDemands,
}

/// Whether a predicate can be discharged.
#[derive(Debug, Clone, PartialEq, Eq, SalsaValue)]
pub(super) enum FormationStatus<'db> {
    /// It type checks as a `bool` const body and does not depend on itself.
    /// Discharge reads its typed body.
    WellFormed(TypedBody<'db>),
    IllFormed,
    Recursive,
}

#[derive(Debug, Clone, PartialEq, Eq, SalsaValue)]
pub(super) struct PredicateFormation<'db> {
    /// The predicate's own diagnostics, reported at its declaration.
    pub(super) diags: Vec<FuncBodyDiag<'db>>,
    pub(super) status: FormationStatus<'db>,
    pub(super) demands: GenerationDemands,
}

impl<'db> PredicateFormation<'db> {
    /// The typed body of a well-formed predicate.
    pub(super) fn well_formed(&self) -> Option<&TypedBody<'db>> {
        match &self.status {
            FormationStatus::WellFormed(typed) => Some(typed),
            FormationStatus::IllFormed | FormationStatus::Recursive => None,
        }
    }
}

/// A body's requirement check: its diagnostics, and whether a requirement it
/// uses depends on itself, which makes a predicate's formation recursive.
#[derive(Default)]
pub(super) struct RequirementCheck<'db> {
    pub(super) diags: Vec<FuncBodyDiag<'db>>,
    pub(super) recursive: bool,
    /// The generation demands the check met: those of the proofs it asked
    /// for and those of the bodies it read.
    pub(super) demands: GenerationDemands,
}

impl<'db> RequirementCheck<'db> {
    fn unmet(
        &mut self,
        primary: DynLazySpan<'db>,
        predicate: Body<'db>,
        failure: RequirementFailure,
    ) {
        self.recursive |= failure == RequirementFailure::Recursive;
        self.diags
            .push(unmet_requirement_diag(primary, predicate, failure, None));
    }

    /// Reports the unmet requirement of a type that only inference gives
    /// at `primary`, naming the type.
    fn unmet_inferred(&mut self, primary: DynLazySpan<'db>, unmet: &TypeRequirementFailure<'db>) {
        self.recursive |= unmet.failure == RequirementFailure::Recursive;
        self.diags.push(unmet_requirement_diag(
            primary,
            unmet.predicate,
            unmet.failure,
            Some(unmet.ty),
        ));
    }

    /// Reports a type application's unmet requirement, and keeps the
    /// application in `entered`.
    fn unmet_type(
        &mut self,
        primary: DynLazySpan<'db>,
        unmet: TypeRequirementFailure<'db>,
        entered: &mut FxHashSet<TyId<'db>>,
    ) {
        entered.insert(unmet.ty);
        self.unmet(primary, unmet.predicate, unmet.failure);
    }

    fn extend(&mut self, other: Self) {
        self.recursive |= other.recursive;
        self.diags.extend(other.diags);
        self.demands.extend(&other.demands);
    }
}

fn unmet_requirement_diag<'db>(
    primary: DynLazySpan<'db>,
    predicate: Body<'db>,
    failure: RequirementFailure,
    inferred: Option<TyId<'db>>,
) -> FuncBodyDiag<'db> {
    BodyDiag::ConstRequirementNotSatisfied {
        primary,
        predicate: predicate.span().into(),
        reason: failure,
        inferred,
    }
    .into()
}

#[salsa::tracked(cycle_initial=formation_cycle_initial)]
pub(super) fn check_predicate_formation<'db>(
    db: &'db dyn HirAnalysisDb,
    body: Body<'db>,
) -> PredicateFormation<'db> {
    let owner = BodyOwner::const_predicate(db, body);
    // A condition the parser could not read has no expression to check or
    // evaluate. The parser reported it, at its position.
    if matches!(body.expr(db).data(db, body), Partial::Absent) {
        let (diags, typed) = infer_body(db, owner);
        return PredicateFormation {
            diags: diags.clone(),
            status: FormationStatus::IllFormed,
            demands: typed.generation_demands().clone(),
        };
    }
    // The condition is checked as every body is (`checked_body`).
    let CheckedBody {
        mut diags,
        typed,
        recursive,
    } = checked_body(db, owner);
    let demands = typed.generation_demands().clone();
    // A recursive failure is absorbing, and is reported once, at this predicate.
    let status = if recursive {
        diags = vec![BodyDiag::RecursiveConstRequirement(body.span().into()).into()];
        FormationStatus::Recursive
    } else if diags_allow_evaluation(db, &diags) {
        FormationStatus::WellFormed(typed)
    } else {
        FormationStatus::IllFormed
    };
    PredicateFormation {
        diags,
        status,
        demands,
    }
}

/// Whether uses of a declaration check `predicate`. A ground predicate, one
/// that mentions no generic parameter, is checked once where it is declared
/// (`check_where_const_predicates`), whether or not anything uses the item,
/// so a use does not report it again.
fn checked_at_uses<'db>(db: &'db dyn HirAnalysisDb, predicate: Body<'db>) -> bool {
    predicate_may_depend_on_params(db, predicate)
}

pub(super) fn predicate_may_depend_on_params<'db>(
    db: &'db dyn HirAnalysisDb,
    body: Body<'db>,
) -> bool {
    !predicate_params(db, body).is_empty()
}

// Requirements scope over function signatures/bodies and ADT fields, but
// their formation must be checked without those assumptions. In particular,
// nested anonymous constants inside a predicate are part of its formation.
fn requirement_premise_owner<'db>(
    db: &'db dyn HirAnalysisDb,
    owner: BodyOwner<'db>,
) -> Option<GenericParamOwner<'db>> {
    if !matches!(
        owner,
        BodyOwner::Func(_, _) | BodyOwner::AnonConstBody { .. }
    ) {
        return None;
    }
    premise_owner_in_scope(db, owner.scope())
}

/// The declaration whose generic parameters the premises at `origin` are
/// stated over (see `caller_premises`).
fn premise_owner_in_scope<'db>(
    db: &'db dyn HirAnalysisDb,
    origin: ScopeId<'db>,
) -> Option<GenericParamOwner<'db>> {
    let mut current = Some(origin);
    while let Some(scope) = current {
        match scope.item() {
            // A trait method can neither state conditions nor assume a header's.
            ItemKind::Func(func)
                if matches!(func.scope().parent_item(db), Some(ItemKind::Trait(_))) =>
            {
                return None;
            }
            item @ (ItemKind::Func(_) | ItemKind::Struct(_) | ItemKind::Enum(_)) => {
                let candidate = WhereClauseOwner::from_item_opt(item)?;
                if candidate
                    .where_clause(db)
                    .const_predicates(db)
                    .iter()
                    .any(|predicate| origin.is_transitive_child_of(db, predicate.scope()))
                {
                    return None;
                }
                return GenericParamOwner::from_item_opt(item);
            }
            item @ (ItemKind::Impl(_) | ItemKind::ImplTrait(_) | ItemKind::TypeAlias(_)) => {
                return GenericParamOwner::from_item_opt(item);
            }
            ItemKind::Body(_) => current = scope.parent(db),
            // A nested declaration does not inherit function premises.
            _ => return None,
        }
    }
    None
}

/// The conditions that hold where premises are stated over `caller`'s
/// generic parameters, each with the substitution that states it there:
/// - the caller's own conditions, when its uses check them;
/// - inside an impl, the conditions of the records and enums in its self
///   type, since every use of the impl instantiates the self type with a
///   checked type (`check_entered_header`, and the receiver and argument
///   types);
/// - in a type alias, the conditions of the aliased type, since every
///   application of the alias is checked after expansion.
///
/// An impl's own `where` conditions are not premises: they are rejected at
/// the impl, and no use checks them. Nor are the conditions of a trait impl's
/// trait arguments: trait solving can select the impl with arguments that no
/// written or checked type holds, as `call(Holder<0> {})` selects
/// `impl<const N: usize> Tr<Bounded<N>> for Holder<N>` for a bound `T: Tr<U>`.
/// So `Bounded<N>` in that header needs a condition the impl cannot state, and
/// the impl is rejected where it writes it.
fn caller_premises<'db>(
    db: &'db dyn HirAnalysisDb,
    caller: GenericParamOwner<'db>,
) -> Result<Vec<(Body<'db>, CompleteSubst<'db>)>, SubstError<'db>> {
    let item = ItemKind::from(caller);
    let mut premises = Vec::new();
    let own = match caller {
        GenericParamOwner::Func(func) => func.is_free_or_inherent(db),
        GenericParamOwner::Struct(_) | GenericParamOwner::Enum(_) => true,
        _ => false,
    };
    if own && let Some(owner) = WhereClauseOwner::from_item_opt(item) {
        let subst = requirement_subst(db, owner, collect_generic_params(db, caller).params(db))?;
        premises.extend(
            owner
                .where_clause(db)
                .const_predicates(db)
                .iter()
                .map(|&predicate| (predicate, subst.clone())),
        );
    }
    let implied = match caller {
        GenericParamOwner::Func(func) => func
            .scope()
            .parent_item(db)
            .and_then(|parent| impl_self_ty(db, parent)),
        GenericParamOwner::Impl(_) | GenericParamOwner::ImplTrait(_) => impl_self_ty(db, item),
        GenericParamOwner::TypeAlias(alias) => {
            Some(lower_type_alias(db, alias).alias_to.instantiate_identity())
        }
        _ => None,
    };
    for ty in caller_args(db, caller, implied.into_iter().collect())? {
        type_conditions(db, ty, &mut premises)?;
    }
    Ok(premises)
}

/// The record or enum declaration of `ty`'s base, which states the
/// conditions of its applications.
fn adt_declaration<'db>(
    db: &'db dyn HirAnalysisDb,
    ty: TyId<'db>,
) -> Option<WhereClauseOwner<'db>> {
    use crate::analysis::ty::adt_def::AdtRef;
    let TyData::TyBase(TyBase::Adt(adt)) = ty.base_ty(db).data(db) else {
        return None;
    };
    Some(match adt.adt_ref(db) {
        AdtRef::Struct(record) => WhereClauseOwner::Struct(record),
        AdtRef::Enum(enum_) => WhereClauseOwner::Enum(enum_),
    })
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum GroundBoundAdmissionCause {
    UnsupportedInput,
    UnsupportedConditions,
    ConditionsNotAdmitted,
    NotProven,
    Incomplete,
}

/// Validate declaration requirements of the proof already selected by the
/// evidence engine. This never selects an implementation or replaces a proof.
///
/// With `header_premises`, the proof is stated under a derive header's own
/// premises. A requirement proved by one of those premises is admitted as that
/// premise, at the root of the proof and inside the conditions of an
/// implementation that proves it, because ordinary implementation selection
/// proves it again for each instance where the generated implementation is used.
pub(crate) fn retained_bound_requirements<'db>(
    db: &'db dyn HirAnalysisDb,
    proof: crate::analysis::ty::evidence::EvidenceId<'db>,
    goal: TraitInstId<'db>,
    origin: ScopeId<'db>,
    span: DynLazySpan<'db>,
    header_premises: bool,
) -> Result<(), (GroundBoundAdmissionCause, Vec<FuncBodyDiag<'db>>)> {
    use crate::analysis::ty::{evidence::Evidence, trait_def::ImplementorOrigin};
    if header_premises && matches!(proof.data(db), Evidence::Assumption(_)) {
        return Ok(());
    }
    let mut declarations = FxHashSet::default();
    for &argument in goal
        .args(db)
        .iter()
        .chain(goal.assoc_type_bindings(db).values())
    {
        // A nominal type that only the conditions of a proof reach is admitted
        // at its declaration here, before any provider runs, as
        // `admit_type_application` admits the types that a written
        // application names.
        if !argument.has_param(db) {
            visit_type_applications(db, argument, &mut |application| {
                if let Some(declaration) = adt_declaration(db, application)
                    && declarations.insert(declaration)
                {
                    let adt = application.adt_def(db).expect("nominal application");
                    admit_adt_declaration(db, adt.adt_ref(db)).map_err(|error| {
                        (
                            GroundBoundAdmissionCause::ConditionsNotAdmitted,
                            error.diagnostics,
                        )
                    })?;
                }
                Ok(())
            })?;
        }
        let mut ignored_demands = GenerationDemands::default();
        if !argument.has_param(db)
            && let Some(unmet) = check_type_requirements(
                db,
                argument,
                origin,
                &FxHashSet::default(),
                &mut ignored_demands,
            )
        {
            return Err((
                GroundBoundAdmissionCause::ConditionsNotAdmitted,
                vec![unmet_requirement_diag(
                    span.clone(),
                    unmet.predicate,
                    unmet.failure,
                    Some(unmet.ty),
                )],
            ));
        }
    }
    // Provisional codec evidence must be completed at the shared instance boundary.
    // It cannot establish admission or justify reconstructing a selected parent.
    if matches!(proof.data(db), Evidence::DeferredSolCodec { .. }) {
        return Err((GroundBoundAdmissionCause::Incomplete, Vec::new()));
    }
    let Some(resolved) = proof.answering(db, goal) else {
        return Err((GroundBoundAdmissionCause::UnsupportedInput, Vec::new()));
    };
    if let ImplementorOrigin::Hir(implementation) = resolved.selected().origin(db) {
        let diagnostics =
            check_where_const_predicates(db, WhereClauseOwner::ImplTrait(implementation));
        if !diagnostics.is_empty() {
            return Err((
                GroundBoundAdmissionCause::ConditionsNotAdmitted,
                diagnostics,
            ));
        }
    }
    if let Evidence::Impl { conds, .. } = proof.data(db) {
        let conditions = resolved.instantiated_constraints(db);
        if conditions.list(db).len() != conds.len() {
            return Err((GroundBoundAdmissionCause::Incomplete, Vec::new()));
        }
        for (&condition, &proof) in conditions.list(db).iter().zip(conds) {
            retained_bound_requirements(
                db,
                proof,
                condition,
                origin,
                span.clone(),
                header_premises,
            )?;
        }
    }
    Ok(())
}

/// Why a ground application could not enter a compiler client. The original
/// ordinary diagnostics remain available; a category is not a proof receipt.
#[derive(Debug)]
pub enum GroundTypeAdmissionKind<'db> {
    UnsupportedInput,
    Declaration,
    Requirement,
    Bound {
        goal: TraitInstId<'db>,
        cause: GroundBoundAdmissionCause,
    },
}

#[derive(Debug)]
pub struct GroundTypeAdmissionError<'db> {
    pub kind: GroundTypeAdmissionKind<'db>,
    pub diagnostics: Vec<FuncBodyDiag<'db>>,
}

impl<'db> GroundTypeAdmissionError<'db> {
    pub fn vouchers(&self) -> Vec<Box<dyn crate::analysis::diagnostics::DiagnosticVoucher + 'db>> {
        self.diagnostics
            .iter()
            .map(FuncBodyDiag::to_voucher)
            .collect()
    }

    pub fn description(&self) -> &'static str {
        use GroundBoundAdmissionCause as E;
        match &self.kind {
            GroundTypeAdmissionKind::UnsupportedInput => "type is not a fully ground valid type",
            GroundTypeAdmissionKind::Declaration => "declaration is not admitted",
            GroundTypeAdmissionKind::Requirement => "type requirement is not admitted",
            GroundTypeAdmissionKind::Bound {
                cause: E::UnsupportedConditions,
                ..
            } => "bound has unsupported conditional nominal requirements",
            GroundTypeAdmissionKind::Bound {
                cause: E::Incomplete,
                ..
            } => "bound proof is incomplete or ambiguous",
            GroundTypeAdmissionKind::Bound {
                cause: E::ConditionsNotAdmitted,
                ..
            } => "bound declaration conditions are not admitted",
            GroundTypeAdmissionKind::Bound {
                cause: E::NotProven,
                ..
            } => "bound is not proven",
            GroundTypeAdmissionKind::Bound { .. } => {
                "bound application is unsupported or unresolved"
            }
        }
    }
}

/// Admit a nominal struct or enum declaration before a compiler client
/// executes. Checks ordinary declaration diagnostics, layout cycles, ground
/// const where-predicates, and written-type requirements of the declaration.
pub fn admit_adt_declaration<'db>(
    db: &'db dyn HirAnalysisDb,
    adt_ref: crate::analysis::ty::adt_def::AdtRef<'db>,
) -> Result<(), GroundTypeAdmissionError<'db>> {
    use crate::semantic::diagnostics::Diagnosable;
    let declaration = match adt_ref {
        crate::analysis::ty::adt_def::AdtRef::Struct(record) => WhereClauseOwner::Struct(record),
        crate::analysis::ty::adt_def::AdtRef::Enum(enum_) => WhereClauseOwner::Enum(enum_),
    };
    let adt = adt_ref.as_adt(db);
    let mut diagnostics: Vec<FuncBodyDiag<'db>> = adt_ref
        .diags(db)
        .into_iter()
        .map(FuncBodyDiag::from)
        .collect();
    if let Some(cycle) = crate::analysis::ty::adt_cycle_diagnostic(db, adt) {
        diagnostics.push(TyDiagCollection::from(cycle).into());
    }
    diagnostics.extend(check_where_const_predicates(db, declaration));
    diagnostics.extend(written_type_check(db, declaration.into()).iter().cloned());
    if !diagnostics.is_empty() {
        return Err(GroundTypeAdmissionError {
            kind: GroundTypeAdmissionKind::Declaration,
            diagnostics,
        });
    }
    Ok(())
}

/// Admit a fully ground type at an authored application before a compiler
/// client executes. Initial bound proof has no target/self premises. Reuses
/// ordinary declaration and use diagnostics; it neither proves the generated
/// trait impl nor introduces a new proof or field-graph policy.
pub fn admit_ground_type_application<'db>(
    db: &'db dyn HirAnalysisDb,
    ty: TyId<'db>,
    origin: ItemKind<'db>,
    span: DynLazySpan<'db>,
) -> Result<(), GroundTypeAdmissionError<'db>> {
    admit_type_application(db, ty, origin, span, None)
}

/// Admit the target of an explicit derive header that declares binders, before
/// its provider executes: the checks of a ground application, under the
/// header's own premises. A requirement proved by a premise the header states
/// is admitted as that premise, because ordinary implementation selection
/// proves it again for each instance where the generated implementation is
/// used. Constant requirements over the binders are likewise checked there.
pub fn admit_header_type_application<'db>(
    db: &'db dyn HirAnalysisDb,
    ty: TyId<'db>,
    header: ItemKind<'db>,
    span: DynLazySpan<'db>,
) -> Result<(), GroundTypeAdmissionError<'db>> {
    admit_type_application(db, ty, header, span, Some(header))
}

fn admit_type_application<'db>(
    db: &'db dyn HirAnalysisDb,
    ty: TyId<'db>,
    origin: ItemKind<'db>,
    span: DynLazySpan<'db>,
    header: Option<ItemKind<'db>>,
) -> Result<(), GroundTypeAdmissionError<'db>> {
    use crate::analysis::ty::trait_resolution::{
        TraitSolveCx, WellFormedness, check_ty_wf, constraint::ty_constraints,
    };
    let ground = crate::analysis::ty::const_ty::ty_is_fully_ground(db, ty);
    let admissible = ground
        || header.is_some_and(|header| crate::core::meta::ground_over_header(db, ty, header));
    if !ty.is_star_kind(db) || ty.has_invalid(db) || !admissible {
        return Err(GroundTypeAdmissionError {
            kind: GroundTypeAdmissionKind::UnsupportedInput,
            diagnostics: Vec::new(),
        });
    }
    // A header's target is proved under the header's own premises: its
    // binders and requirements, as a handwritten implementation's would be.
    let context = TraitSolveCx::new(db, origin.scope(), Tier::All);
    let context = match header.and_then(crate::hir_def::GenericParamOwner::from_item_opt) {
        Some(owner) => context.with_assumptions(
            crate::analysis::ty::trait_resolution::constraint::collect_constraints(db, owner)
                .instantiate_identity(),
        ),
        None => context,
    };
    let mut declarations = FxHashSet::default();
    visit_type_applications(db, ty, &mut |application| {
        if let Some(declaration) = adt_declaration(db, application)
            && declarations.insert(declaration)
        {
            let adt = application.adt_def(db).expect("nominal application");
            admit_adt_declaration(db, adt.adt_ref(db))?;
        }
        for &bound in ty_constraints(db, application).list(db) {
            let goal = bound.normalize(db, origin.scope(), context.assumptions());
            let admitted = crate::analysis::ty::evidence::prove(db, context, goal)
                .ok_or((GroundBoundAdmissionCause::NotProven, Vec::new()))
                .and_then(|proof| {
                    retained_bound_requirements(
                        db,
                        proof,
                        goal,
                        origin.scope(),
                        span.clone(),
                        header.is_some(),
                    )
                });
            if let Err((cause, mut diagnostics)) = admitted {
                if diagnostics.is_empty() {
                    diagnostics.push(
                        TyDiagCollection::from(TraitConstraintDiag::TraitBoundNotSat {
                            span: span.clone(),
                            primary_goal: goal,
                            unsat_subgoal: None,
                            required_by: None,
                        })
                        .into(),
                    );
                }
                return Err(GroundTypeAdmissionError {
                    kind: GroundTypeAdmissionKind::Bound { goal, cause },
                    diagnostics,
                });
            }
        }
        Ok(())
    })?;
    if let WellFormedness::IllFormed { goal, subgoal } = check_ty_wf(db, context, ty) {
        return Err(GroundTypeAdmissionError {
            kind: GroundTypeAdmissionKind::Requirement,
            diagnostics: vec![
                TyDiagCollection::from(TraitConstraintDiag::TraitBoundNotSat {
                    span: span.clone(),
                    primary_goal: goal,
                    unsat_subgoal: subgoal,
                    required_by: None,
                })
                .into(),
            ],
        });
    }
    // Existing written-position ownership includes nested anonymous constants
    // and aliases. Ground declaration failures were already checked above.
    let diagnostics = written_type_check(db, origin).clone();
    if !diagnostics.is_empty() {
        return Err(GroundTypeAdmissionError {
            kind: GroundTypeAdmissionKind::Requirement,
            diagnostics,
        });
    }
    let mut ignored_demands = GenerationDemands::default();
    if ground
        && let Some(unmet) = check_type_requirements(
            db,
            ty,
            origin.scope(),
            &FxHashSet::default(),
            &mut ignored_demands,
        )
    {
        return Err(GroundTypeAdmissionError {
            kind: GroundTypeAdmissionKind::Requirement,
            diagnostics: vec![unmet_requirement_diag(
                span,
                unmet.predicate,
                unmet.failure,
                None,
            )],
        });
    }
    Ok(())
}

/// Shared postorder traversal of existing type applications. This follows
/// type arguments only; ADT field-graph policy belongs to declaration checks.
fn visit_type_applications<'db, E>(
    db: &'db dyn HirAnalysisDb,
    ty: TyId<'db>,
    visit: &mut impl FnMut(TyId<'db>) -> Result<(), E>,
) -> Result<(), E> {
    for &arg in ty.decompose_ty_app(db).1 {
        visit_type_applications(db, arg, visit)?;
    }
    visit(ty)
}

/// The conditions of each fully applied record or enum in `ty`, instantiated
/// with its arguments.
fn type_conditions<'db>(
    db: &'db dyn HirAnalysisDb,
    ty: TyId<'db>,
    conditions: &mut Vec<(Body<'db>, CompleteSubst<'db>)>,
) -> Result<(), SubstError<'db>> {
    visit_type_applications(db, ty, &mut |ty| {
        let (_, args) = ty.decompose_ty_app(db);
        let Some(declaration) = adt_declaration(db, ty) else {
            return Ok(());
        };
        let predicates = declaration.where_clause(db).const_predicates(db);
        if predicates.is_empty() {
            return Ok(());
        }
        let subst = requirement_subst(db, declaration, args)?;
        conditions.extend(
            predicates
                .iter()
                .map(|&predicate| (predicate, subst.clone())),
        );
        Ok(())
    })
}

/// A condition of a record or enum in `ty`, if any.
fn first_condition<'db>(db: &'db dyn HirAnalysisDb, ty: TyId<'db>) -> Option<Body<'db>> {
    visit_type_applications(db, ty, &mut |ty| match adt_declaration(db, ty).and_then(
        |declaration| {
            declaration
                .where_clause(db)
                .const_predicates(db)
                .first()
                .copied()
        },
    ) {
        Some(predicate) => Err(predicate),
        None => Ok(()),
    })
    .err()
}

/// Checks the requirements of the types and callees that enter a typed body.
///
/// Requirements are checked where a type enters the body: a written type
/// (`written_type_check`), a path that passes through an application, or an
/// instantiating expression. A path does not report an application that a
/// written type carries, and an expression does not report one that either
/// carries, since those report it. A pattern, a binding use, or a block or
/// branch only carries a type that entered elsewhere, so checking it again
/// repeats that report. A function-typed expression is not checked for its
/// type arguments here: they are written types, checked where they are
/// written, or inferred, and the check of inferred types at the end covers
/// them. An item reached through a path checks the header types it
/// instantiates that no checked value carries (`check_entered_header`).
pub(super) fn check_body_requirements<'db>(
    db: &'db dyn HirAnalysisDb,
    owner: BodyOwner<'db>,
    typed: &TypedBody<'db>,
) -> RequirementCheck<'db> {
    let Some(body) = typed.body() else {
        return RequirementCheck::default();
    };
    let mut checker = BodyRequirements::new(db, owner, typed, body);
    checker.check_path_applications();
    let mut entered = Vec::new();
    for (expr, data) in body.exprs(db).iter() {
        if !checker.carries(expr) {
            entered.push(checker.check_expr(expr, data));
        }
        if matches!(
            typed.record_init_lowering(expr),
            Some(RecordInitLowering::Struct)
        ) && let Some(Expr::RecordInit(Partial::Present(path), _)) = data.borrowed().to_opt()
        {
            let hir_ty = crate::hir_def::TypeId::new(db, TypeKind::Path(Partial::Present(*path)));
            let deferred = super::super::ty_lower::lower_hir_ty_deferred(
                db,
                hir_ty,
                body.scope(),
                typed.assumptions(),
            );
            let cx = TraitSolveCx::new(db, body.scope(), Tier::All)
                .with_assumptions(typed.assumptions())
                .with_choices(typed.expr_choices(expr));
            if let Some(goal) = type_frame_read(db, deferred, cx, &mut checker.check.demands) {
                checker.check.diags.push(
                    BodyDiag::ChosenTypeRead {
                        primary: expr.span(body).into(),
                        goal,
                    }
                    .into(),
                );
            }
        }
    }
    let mut check = checker.check_inferred_types(&entered);
    let signature = match owner {
        BodyOwner::Func(func, _) => Some(ItemKind::Func(func)),
        BodyOwner::Const(const_) => Some(ItemKind::Const(const_)),
        _ => None,
    };
    for item in signature.into_iter().chain([ItemKind::Body(body)]) {
        for (nested, expected) in written_const_bodies_of(db, item) {
            check
                .demands
                .extend(&anon_const_position_check(db, nested, expected).demands);
        }
    }
    for entry in if typed.has_chosen_impls() {
        written_types(db, body.into())
    } else {
        &[]
    } {
        if let WrittenEntry::ConstBodies(bodies, expr) = entry {
            for &(nested, expected) in bodies {
                if let Some(choices) = typed.choices_at(db, *expr, nested.scope()) {
                    let cx = TraitSolveCx::new(db, nested.scope(), Tier::All)
                        .with_assumptions(typed.assumptions())
                        .with_choices(Some(choices));
                    let ty = TyId::const_ty(
                        db,
                        crate::analysis::ty::const_ty::ConstTyId::from_body(
                            db,
                            nested,
                            Some(expected),
                            None,
                        ),
                    );
                    if let Some(goal) = type_frame_read(db, ty, cx, &mut check.demands) {
                        check.diags.push(
                            BodyDiag::ChosenTypeRead {
                                primary: nested.expr(db).span(nested).into(),
                                goal,
                            }
                            .into(),
                        );
                    }
                }
            }
        }
        if let WrittenEntry::Type(written) = entry
            && let Some(choices) = typed.choices_at(db, written.expr, written.scope)
        {
            let deferred = super::super::ty_lower::lower_hir_ty_deferred(
                db,
                written.syntax,
                written.scope,
                typed.assumptions(),
            );
            let cx = TraitSolveCx::new(db, written.scope, Tier::All)
                .with_assumptions(typed.assumptions())
                .with_choices(Some(choices));
            if let Some(goal) = type_frame_read(db, deferred, cx, &mut check.demands) {
                check.diags.push(
                    BodyDiag::ChosenTypeRead {
                        primary: written.span.clone(),
                        goal,
                    }
                    .into(),
                );
            }
        }
    }
    for (nested, expected, expr) in expression_const_bodies(db, owner, body, typed) {
        check.extend(anon_const_position_check(db, nested, expected));
        if typed.has_chosen_impls()
            && let Some(choices) = typed.choices_at(db, expr, nested.scope())
        {
            let cx = TraitSolveCx::new(db, nested.scope(), Tier::All)
                .with_assumptions(typed.assumptions())
                .with_choices(Some(choices));
            let ty = TyId::const_ty(
                db,
                crate::analysis::ty::const_ty::ConstTyId::from_body(
                    db,
                    nested,
                    Some(expected),
                    None,
                ),
            );
            if let Some(goal) = type_frame_read(db, ty, cx, &mut check.demands) {
                check.diags.push(
                    BodyDiag::ChosenTypeRead {
                        primary: nested.expr(db).span(nested).into(),
                        goal,
                    }
                    .into(),
                );
            }
        }
    }
    check
}

fn is_function_ty<'db>(db: &'db dyn HirAnalysisDb, ty: TyId<'db>) -> bool {
    matches!(ty.base_ty(db).data(db), TyData::TyBase(TyBase::Func(_)))
}

/// An expression that `check_body_requirements` checked, with its type.
struct CheckedExpr<'db> {
    expr: ExprId,
    ty: TyId<'db>,
    /// Whether a requirement of `ty` failed.
    failed: bool,
}

/// The state of `check_body_requirements` for one body.
struct BodyRequirements<'a, 'db> {
    db: &'db dyn HirAnalysisDb,
    scope: ScopeId<'db>,
    typed: &'a TypedBody<'db>,
    body: Body<'db>,
    /// The generic owner whose conditions discharge a use's requirements.
    premise_owner: Option<GenericParamOwner<'db>>,
    /// The callee expressions of the body's calls.
    direct_callees: FxHashSet<ExprId>,
    /// The applications that a written type or a path carries, which an
    /// expression does not report again.
    written: FxHashSet<TyId<'db>>,
    /// The failing applications reported so far.
    entered: FxHashSet<TyId<'db>>,
    check: RequirementCheck<'db>,
}

impl<'a, 'db> BodyRequirements<'a, 'db> {
    fn new(
        db: &'db dyn HirAnalysisDb,
        owner: BodyOwner<'db>,
        typed: &'a TypedBody<'db>,
        body: Body<'db>,
    ) -> Self {
        let direct_callees = body
            .exprs(db)
            .values()
            .filter_map(|expr| match expr.borrowed().to_opt()? {
                Expr::Call(callee, _) => Some(*callee),
                _ => None,
            })
            .collect();
        let written = written_applications(db, owner);
        let mut check = RequirementCheck::default();
        for &ty in &written {
            let _ = check_own_type_requirements(
                db,
                ty,
                owner.scope(),
                &FxHashSet::default(),
                &mut check.demands,
            );
        }
        Self {
            db,
            scope: owner.scope(),
            typed,
            body,
            premise_owner: requirement_premise_owner(db, owner),
            direct_callees,
            written,
            entered: FxHashSet::default(),
            check,
        }
    }

    /// Whether `expr` only carries a type that entered elsewhere.
    fn carries(&self, expr: ExprId) -> bool {
        self.typed.expr_binding(expr).is_some()
            || matches!(
                expr.data(self.db, self.body).borrowed().to_opt(),
                Some(Expr::Block(..) | Expr::If(..) | Expr::Match(..) | Expr::With(..))
            )
    }

    /// Whether `expr` is a path that names a function, as opposed to a
    /// binding use or another expression that holds a function value.
    fn names_function_value(&self, expr: ExprId) -> bool {
        self.typed.expr_binding(expr).is_none()
            && matches!(
                expr.data(self.db, self.body).borrowed().to_opt(),
                Some(Expr::Path(..))
            )
    }

    fn unmet_type_at(&mut self, expr: ExprId, unmet: TypeRequirementFailure<'db>) {
        self.check
            .unmet_type(expr.span(self.body).into(), unmet, &mut self.entered);
    }

    /// Checks the applications that the body's paths pass through, once per
    /// site, and adds them to the written applications.
    fn check_path_applications(&mut self) {
        let mut reported_paths = FxHashSet::default();
        for (site, application) in self.typed.path_applications() {
            if !reported_paths.insert((site, *application)) {
                continue;
            }
            if let Some(unmet) = check_path_application(
                self.db,
                *application,
                self.scope,
                &self.written,
                &mut self.check.demands,
            ) {
                self.check
                    .unmet_type(site.clone(), unmet, &mut self.entered);
            }
        }
        self.written
            .extend(self.typed.path_applications().iter().map(|&(_, ty)| ty));
    }

    /// Checks the type of an expression that does not only carry one, the
    /// header types a constant reference enters, and a callee's
    /// requirements.
    fn check_expr(&mut self, expr: ExprId, data: &Partial<Expr<'db>>) -> CheckedExpr<'db> {
        let ty = self.typed.expr_ty(self.db, expr);
        let mut failed = false;
        if !is_function_ty(self.db, ty)
            && let Some(unmet) = check_type_requirements(
                self.db,
                ty,
                self.scope,
                &self.written,
                &mut self.check.demands,
            )
        {
            failed = true;
            self.unmet_type_at(expr, unmet);
        }
        if let Some(headers) = const_ref_headers(self.db, self.typed, expr)
            && let Some(unmet) = check_entered_header(
                self.db,
                self.typed,
                expr,
                headers,
                self.scope,
                &self.written,
                &mut self.check.demands,
            )
        {
            self.unmet_type_at(expr, unmet);
        }
        self.check_callee(expr, data, ty);
        CheckedExpr { expr, ty, failed }
    }

    /// Checks the requirements of the function or constructor that `expr`
    /// calls or names as a value.
    fn check_callee(&mut self, expr: ExprId, data: &Partial<Expr<'db>>, ty: TyId<'db>) {
        let callable = self.typed.callable_expr(expr);
        if callable.is_none() && self.direct_callees.contains(&expr) {
            return;
        }
        // A function value enters the body where it is written, at a path
        // that names the function. A call through anything else, such as a
        // binding, block, branch or field, calls such a value, whose
        // requirements were checked there. A call of a callable value runs
        // its callable trait's method, whose requirements are checked here.
        if let Some(Expr::Call(callee, _)) = data.borrowed().to_opt()
            && !self.names_function_value(*callee)
            && self.typed.call_receiver(self.db, expr).is_none()
        {
            return;
        }
        let (definition, args) = match callable {
            Some(callable) => (callable.callable_def(), callable.generic_args()),
            // Any other expression with a function type, such as a field
            // read, carries a value written elsewhere.
            None if !self.names_function_value(expr) => return,
            None => {
                let (base, args) = ty.decompose_ty_app(self.db);
                let TyData::TyBase(TyBase::Func(definition)) = base.data(self.db) else {
                    return;
                };
                (*definition, args)
            }
        };
        match definition {
            CallableDef::Func(func) => {
                self.check_callee_headers(expr, func, args);
                self.discharge_callee_conditions(expr, func, args);
            }
            CallableDef::VariantCtor(_) | CallableDef::StructCtor(_) => {
                self.check_constructor_value(expr, data, definition, args);
            }
        }
    }

    /// A constructor used as a value enters its enum type here, since no call
    /// expression instantiates it. A called constructor's enum type enters at
    /// the call, whose type is checked in `check_expr`.
    fn check_constructor_value(
        &mut self,
        expr: ExprId,
        data: &Partial<Expr<'db>>,
        definition: CallableDef<'db>,
        args: &[TyId<'db>],
    ) {
        if matches!(data.borrowed().to_opt(), Some(Expr::Path(..)))
            && !self.direct_callees.contains(&expr)
            && let Some(unmet) = check_type_requirements(
                self.db,
                definition.ret_ty(self.db).instantiate(self.db, args),
                self.scope,
                &self.written,
                &mut self.check.demands,
            )
        {
            self.unmet_type_at(expr, unmet);
        }
    }

    /// Checks the header types that a use of `func` instantiates.
    fn check_callee_headers(&mut self, expr: ExprId, func: Func<'db>, args: &[TyId<'db>]) {
        match callee_headers(self.db, func, args) {
            Ok(headers) => {
                if let Some(unmet) = check_entered_header(
                    self.db,
                    self.typed,
                    expr,
                    headers,
                    self.scope,
                    &self.written,
                    &mut self.check.demands,
                ) {
                    self.unmet_type_at(expr, unmet);
                }
            }
            // The instantiated headers are unknown, so a condition of a record
            // or enum that they could carry, from the declared header or from
            // the use's arguments, fails as a condition that discharge cannot
            // instantiate does.
            Err(_) => {
                if let Some(predicate) = declared_callee_headers(self.db, func)
                    .into_iter()
                    .chain(args.iter().copied())
                    .find_map(|ty| first_condition(self.db, ty))
                {
                    self.check.unmet(
                        expr.span(self.body).into(),
                        predicate,
                        RequirementFailure::NotInstantiable,
                    );
                }
            }
        }
    }

    /// Discharges the conditions of `func` for a use with `args`.
    ///
    /// Conditions are supported on free functions and inherent methods.
    /// Other associated or generic owner contexts are rejected at their
    /// declarations. Inherent calls keep ordinary method resolution:
    /// requirements constrain the resolved call and do not take part in
    /// candidate selection.
    fn discharge_callee_conditions(&mut self, expr: ExprId, func: Func<'db>, args: &[TyId<'db>]) {
        let db = self.db;
        let predicates = WhereClauseOwner::Func(func)
            .where_clause(db)
            .const_predicates(db);
        if predicates.is_empty() || !func.is_free_or_inherent(db) {
            return;
        }
        // Only a use whose arguments mention the owner's parameters can be
        // discharged by the owner's own conditions.
        let premise_owner = self
            .premise_owner
            .filter(|_| args.iter().any(|ty| ty.has_param(db)));
        for &predicate in predicates
            .iter()
            .filter(|&&predicate| checked_at_uses(db, predicate))
        {
            let discharged = discharge_requirement(
                db,
                WhereClauseOwner::Func(func),
                predicate,
                args.to_vec(),
                premise_owner,
            );
            self.check.demands.extend(&discharged.demands);
            if let Discharge::Fails(failure) = discharged.outcome {
                self.check
                    .unmet(expr.span(self.body).into(), predicate, failure);
            }
        }
    }

    /// Checks every type that inference gave an expression, whatever the
    /// position: the expression's own type, including a function value's
    /// generic arguments, and the generic arguments inferred for each call and
    /// method call.
    ///
    /// The checks in `check_expr` find the positions where a type enters;
    /// this one does not depend on listing them. It catches, for example,
    /// `U = Bounded<0>` inferred by trait solving for `call(Holder<0> {})`
    /// with `fn call<U, T: Tr<U>>(_ x: T)`, which no written type, path or
    /// expression type holds. An application reported before is not reported
    /// again, and any other is reported once, at the first expression that
    /// carries it. Patterns, binding uses, blocks and branches are left out:
    /// their types come from an expression here or from the signature, whose
    /// written types report their own failures.
    ///
    /// An expression type that `check_expr` found no failure in has none here
    /// either, since `reported` only adds to `written`, so only a function
    /// value's type and the types that failed there are looked at again. A
    /// failure in a function value's type or a call's generic arguments is in
    /// a type that inference supplied, so its error names the type. A further
    /// failure in an expression type that already failed is not: the
    /// expression's type gives it, as it gave the first.
    fn check_inferred_types(self, exprs: &[CheckedExpr<'db>]) -> RequirementCheck<'db> {
        let Self {
            db,
            scope,
            typed,
            body,
            written,
            entered,
            mut check,
            ..
        } = self;
        let mut reported = written;
        reported.extend(entered);
        for &CheckedExpr { expr, ty, failed } in exprs {
            let own = if is_function_ty(db, ty) {
                Some((ty, true))
            } else {
                failed.then_some((ty, false))
            };
            let callable_args = typed
                .callable_expr(expr)
                .map(|callable| callable.generic_args())
                .unwrap_or_default();
            let types = own
                .into_iter()
                .chain(callable_args.iter().map(|&ty| (ty, true)));
            for (ty, inferred) in types {
                while let Some(unmet) =
                    check_type_requirements(db, ty, scope, &reported, &mut check.demands)
                {
                    reported.insert(unmet.ty);
                    if inferred {
                        check.unmet_inferred(expr.span(body).into(), &unmet);
                    } else {
                        check.unmet(expr.span(body).into(), unmet.predicate, unmet.failure);
                    }
                }
            }
        }
        check
    }
}

/// What an anonymous constant checked against `expected` reports at its
/// position: its unmet requirements, or the inference failures that its
/// type's error cannot show. Type lowering evaluates such a constant but does
/// not check its requirements, since checking them evaluates code, which can
/// lower the type the constant is part of. So the constant's position owns
/// them, and its owner calls this: `check_body_requirements` for expression
/// positions and `check_declared_type_requirements` for types.
fn anon_const_position_check<'db>(
    db: &'db dyn HirAnalysisDb,
    body: Body<'db>,
    expected: TyId<'db>,
) -> RequirementCheck<'db> {
    use crate::analysis::ty::const_ty::{ConstBodyFailure, const_body_failure};
    let owner = BodyOwner::anon_const(body, expected);
    let (diags, typed) = infer_body(db, owner);
    if diags_allow_evaluation(db, diags) {
        let mut check = check_body_requirements(db, owner, typed);
        check.demands.extend(typed.generation_demands());
        if typed.has_chosen_impls() {
            let cx = TraitSolveCx::new(db, body.scope(), Tier::All)
                .with_assumptions(typed.assumptions());
            let ty = TyId::const_ty(
                db,
                crate::analysis::ty::const_ty::ConstTyId::from_body(db, body, Some(expected), None),
            );
            if let Some(goal) = type_frame_read(db, ty, cx, &mut check.demands) {
                check.diags.push(
                    BodyDiag::ChosenTypeRead {
                        primary: body.expr(db).span(body).into(),
                        goal,
                    }
                    .into(),
                );
            }
        }
        return check;
    }
    // A lone path to a constant is evaluated at its declaration. The
    // declaration owns evaluation failures, but cannot report whether the
    // path is visible from this use.
    let position = body.scope().parent(db).unwrap_or(body.scope());
    let mut check = RequirementCheck::default();
    check.demands.extend(typed.generation_demands());
    if crate::analysis::ty::ty_lower::const_body_names_a_constant(
        db,
        body,
        position,
        typed.assumptions(),
    ) {
        check.diags.extend(
            diags
                .iter()
                .filter(|diag| {
                    matches!(
                        diag,
                        FuncBodyDiag::NameRes(PathResDiag::Invisible(..))
                            | FuncBodyDiag::Ty(TyDiagCollection::PathRes(PathResDiag::Invisible(
                                ..
                            )))
                    )
                })
                .cloned(),
        );
    } else if let ConstBodyFailure::AtPosition(_) = const_body_failure(db, owner, diags, typed) {
        check.diags = diags.clone();
    }
    check
}

/// The anonymous constants written directly in `path`'s segments, such as
/// `{ n + 1 }` in `Bounded<{ n + 1 }>::helper`.
fn path_const_bodies<'db>(db: &'db dyn HirAnalysisDb, path: PathId<'db>) -> Vec<Body<'db>> {
    let mut bodies = Vec::new();
    let mut segment = Some(path);
    while let Some(current) = segment {
        bodies.extend(generic_arg_const_bodies(db, current.generic_args(db)));
        segment = current.parent(db);
    }
    bodies
}

fn generic_arg_const_bodies<'db>(
    db: &'db dyn HirAnalysisDb,
    args: GenericArgListId<'db>,
) -> impl Iterator<Item = Body<'db>> + 'db {
    args.data(db).iter().filter_map(|arg| match arg {
        GenericArg::Const(arg) => arg.value.to_opt(),
        _ => None,
    })
}

/// Pairs each of `bodies` with the type lowering checks it against, read
/// from `lowered`, a lowering that deferred its anonymous constants.
fn positioned_const_bodies<'db>(
    db: &'db dyn HirAnalysisDb,
    lowered: &[TyId<'db>],
    bodies: &[Body<'db>],
) -> Vec<(Body<'db>, TyId<'db>)> {
    unevaluated_const_bodies(db, lowered)
        .into_iter()
        .filter(|(body, _)| bodies.contains(body))
        .collect()
}

/// The anonymous constants passed to `path`'s segments, each with the type of
/// the parameter it is passed to, read from that segment's own resolution in
/// `resolutions` (a lowering that deferred its anonymous constants). An
/// argument is checked there even when its value never reaches what the path
/// names: an alias can drop it, and a qualifier such as `Holder<{ n }>` in
/// `Holder<{ n }>::Out` may only select an impl. A segment that did not
/// resolve is reported by resolution. A type, trait or callable segment's
/// resolution holds its arguments, and an argument it has no parameter for
/// is reported by lowering as an arity error. An enum variant or module
/// segment has no generic parameters and its resolution holds no arguments,
/// so arguments written on it, such as `{ n }` in `Choice::Empty<{ n }>`,
/// are not found here. Resolution does not reject them either, and nothing
/// evaluates them. The explicit arguments of a callable are applied with the
/// call, so its uses check them (`expression_const_bodies`).
fn segment_const_args<'db>(
    db: &'db dyn HirAnalysisDb,
    path: PathId<'db>,
    resolutions: &[(PathId<'db>, PathRes<'db>)],
) -> Vec<(Body<'db>, TyId<'db>)> {
    let mut found = Vec::new();
    let mut segment = Some(path);
    while let Some(current) = segment {
        segment = current.parent(db);
        let args = current.generic_args(db);
        let bodies: Vec<_> = generic_arg_const_bodies(db, args).collect();
        if bodies.is_empty() {
            continue;
        }
        let Some(res) = resolutions
            .iter()
            .rev()
            .find_map(|(resolved, res)| (*resolved == current).then_some(res))
        else {
            continue;
        };
        match res {
            // An alias's arguments are its own parameters', whether or not the
            // aliased type uses them.
            PathRes::TyAlias(alias, ..) => {
                for (arg, param) in args.data(db).iter().zip(alias.params(db)) {
                    if let GenericArg::Const(arg) = arg
                        && let Partial::Present(body) = arg.value
                        && let Some(expected) = param.const_ty_ty(db)
                    {
                        found.push((body, expected));
                    }
                }
            }
            res => found.extend(positioned_const_bodies(
                db,
                &path_res_tys(db, res.clone()),
                &bodies,
            )),
        }
    }
    found
}

/// The type of an array's length, which a length is checked against.
fn array_length_ty<'db>(db: &'db dyn HirAnalysisDb) -> Option<TyId<'db>> {
    TyId::array(db, TyId::unit(db)).applicable_ty(db)?.const_ty
}

/// The types a path resolution carries, including trait arguments.
fn path_res_tys<'db>(db: &'db dyn HirAnalysisDb, res: PathRes<'db>) -> Vec<TyId<'db>> {
    let mut tys = Vec::new();
    match res {
        PathRes::Trait(inst) | PathRes::TraitMethod(inst, _) => {
            tys.extend(inst.args(db).iter().copied());
        }
        PathRes::TraitConst(receiver, inst, _) => {
            tys.push(receiver);
            tys.extend(inst.args(db).iter().copied());
        }
        res => {
            res.map_over_ty(|ty| {
                tys.push(ty);
                ty
            });
        }
    }
    tys
}

/// What the arguments that path resolutions apply must meet, which the
/// resolved types do not hold. Path resolution reports every segment it
/// resolves, so the lowering of a written type and the inference of a body
/// collect these for every prefix of every path they resolve, and the checks
/// read them from there: a written type's (`written_type_check`), and a
/// body's after inference, which supplies the arguments an alias is named
/// without (`check_body_requirements` and `TyCheckerFinalizer`).
#[derive(Debug, Clone, Default, PartialEq, Eq, SalsaValue)]
pub(crate) struct PathRequirements<'db> {
    /// The applications of records and enums with conditions that the
    /// resolutions carry, at any depth: `Bounded<0>` for the segment
    /// `Bounded<0>` of `Bounded<0>::Out`, or for the receiver of
    /// `Bounded<0>::L`.
    pub(crate) applications: Vec<TyId<'db>>,
    /// The bounds of the parameters of the aliases they name, on the
    /// arguments: `bool: Preset` for `Tagged<bool>` in `Tagged<bool>::new`
    /// with `type Tagged<T: Preset> = Small`. The alias's expansion does not
    /// hold them, even when it uses the parameter.
    pub(crate) bounds: Vec<TraitInstId<'db>>,
}

impl<'db> PathRequirements<'db> {
    /// Adds what the resolution of one segment requires. This reads only
    /// declarations, so inference can call it while it resolves.
    pub(crate) fn add(&mut self, db: &'db dyn HirAnalysisDb, res: &PathRes<'db>) {
        fn collect<'db>(db: &'db dyn HirAnalysisDb, ty: TyId<'db>, found: &mut Vec<TyId<'db>>) {
            for &arg in ty.decompose_ty_app(db).1 {
                collect(db, arg, found);
            }
            if adt_declaration(db, ty).is_some_and(|declaration| {
                !declaration.where_clause(db).const_predicates(db).is_empty()
            }) && !found.contains(&ty)
            {
                found.push(ty);
            }
        }
        for ty in path_res_tys(db, res.clone()) {
            collect(db, ty, &mut self.applications);
        }
        if let PathRes::TyAlias(alias, _, Some(args)) = res {
            let bounds = collect_constraints(db, alias.alias.into()).instantiate(db, args);
            self.bounds.extend(bounds.list(db));
        }
    }
}

/// The first unmet requirement of an application that a path passed through.
/// A partial application, such as `Bounded` in `Bounded::helper()`, is not an
/// instantiation: inference supplies its arguments, and the header it
/// instantiates is checked where the item is used (`check_entered_header`).
/// A partial application written as a type is checked as that type.
fn check_path_application<'db>(
    db: &'db dyn HirAnalysisDb,
    ty: TyId<'db>,
    scope: ScopeId<'db>,
    reported: &FxHashSet<TyId<'db>>,
    demands: &mut GenerationDemands,
) -> Option<TypeRequirementFailure<'db>> {
    let declaration = adt_declaration(db, ty)?;
    let arity = collect_generic_params(db, declaration.into())
        .params(db)
        .len();
    if ty.decompose_ty_app(db).1.len() != arity {
        return None;
    }
    check_type_requirements(db, ty, scope, reported, demands)
}

/// The anonymous constants a body writes in expression and pattern
/// positions, with the type each position checks it against: array repeat
/// lengths, explicit const arguments of calls, method calls and function
/// values, and const arguments of the other path segments. Types written in
/// the body are covered by `check_declared_type_requirements`.
pub(super) fn expression_const_bodies<'db>(
    db: &'db dyn HirAnalysisDb,
    owner: BodyOwner<'db>,
    body: Body<'db>,
    typed: &TypedBody<'db>,
) -> Vec<(Body<'db>, TyId<'db>, Option<ExprId>)> {
    let checked_const_ty = |ty: TyId<'db>| match ty.data(db) {
        TyData::ConstTy(const_ty) if !ty.has_invalid(db) => Some(const_ty.ty(db)),
        _ => None,
    };
    // The callable an expression calls or names, with the generic arguments
    // inference gave it. A call whose explicit arguments failed has no
    // checked callable, so its definition is found again from its path or
    // receiver, without arguments.
    let callee = |expr: ExprId| -> Option<(CallableDef<'db>, Vec<TyId<'db>>)> {
        if let Some(callable) = typed.callable_expr(expr) {
            return Some((callable.callable_def(), callable.generic_args().to_vec()));
        }
        let (base, generic_args) = typed.expr_ty(db, expr).decompose_ty_app(db);
        if let TyData::TyBase(TyBase::Func(definition)) = base.data(db) {
            return Some((*definition, generic_args.to_vec()));
        }
        let candidate_def = |candidate: MethodCandidate<'db>| match candidate {
            MethodCandidate::InherentMethod(method) => method.def,
            MethodCandidate::TraitMethod(method) | MethodCandidate::NeedsConfirmation(method) => {
                CallableDef::Func(method.method)
            }
        };
        let definition = match expr.data(db, body).borrowed().to_opt()? {
            Expr::Path(Partial::Present(path)) => {
                let lowering_cx =
                    LoweringContext::deferred().with_choices(typed.expr_choices(expr));
                match resolve_path_with_minter(
                    db,
                    *path,
                    body.scope(),
                    typed.assumptions(),
                    true,
                    &lowering_cx,
                )
                .ok()?
                {
                    PathRes::Func(ty) => match ty.base_ty(db).data(db) {
                        TyData::TyBase(TyBase::Func(definition)) => *definition,
                        _ => return None,
                    },
                    PathRes::Method(_, candidate) => candidate_def(candidate),
                    PathRes::TraitMethod(_, method) => CallableDef::Func(method),
                    _ => return None,
                }
            }
            Expr::MethodCall(receiver, Partial::Present(name), _, _) => {
                let receiver_ty = typed.expr_ty(db, *receiver);
                if receiver_ty.has_invalid(db) {
                    return None;
                }
                candidate_def(
                    select_method_candidate(
                        db,
                        &Canonicalized::new(db, receiver_ty),
                        *name,
                        body.scope(),
                        typed.assumptions(),
                        typed.expr_choices(expr),
                        None,
                    )
                    .ok()?,
                )
            }
            _ => return None,
        };
        Some((definition, Vec::new()))
    };
    // Explicit arguments of a callable's own parameters, which the type
    // checker applies after the path resolves. Each is checked against its
    // parameter's type: the one its checked argument carries, or, for an
    // argument that failed, the parameter's declared type.
    let explicit_args = |expr: ExprId, args: GenericArgListId<'db>| {
        let Some((definition, generic_args)) = callee(expr) else {
            return Vec::new();
        };
        let offset = definition.offset_to_explicit_params_position(db);
        let expected = |index: usize| {
            generic_args
                .get(index)
                .and_then(|&arg| checked_const_ty(arg))
                .or_else(|| {
                    let CallableDef::Func(func) = definition else {
                        return None;
                    };
                    collect_generic_params(db, func.into())
                        .params(db)
                        .get(index)?
                        .const_ty_ty(db)
                })
        };
        args.data(db)
            .iter()
            .enumerate()
            .filter_map(|(idx, arg)| {
                let GenericArg::Const(arg) = arg else {
                    return None;
                };
                let Partial::Present(body) = arg.value else {
                    return None;
                };
                Some((body, expected(offset + idx)?))
            })
            .collect::<Vec<_>>()
    };
    // Arguments of the path's segments, which path resolution applies, each
    // checked against its segment's own resolution (`segment_const_args`).
    let segment_args = |path: PathId<'db>, scope: ScopeId<'db>, value: bool| {
        if path_const_bodies(db, path).is_empty() {
            return Vec::new();
        }
        let lowering_cx = LoweringContext::deferred().recording_resolutions();
        let resolve = |value| {
            resolve_path_with_minter(db, path, scope, typed.assumptions(), value, &lowering_cx)
        };
        // A tail that is not a value can still be a type, as a record's is.
        if resolve(value).is_err() {
            let _ = resolve(!value);
        }
        segment_const_args(db, path, &lowering_cx.into_resolutions())
    };

    // Each body with the expression it is written in, whose choices it is
    // under; a pattern has none of its own.
    let mut found: Vec<(Body<'db>, TyId<'db>, Option<ExprId>)> = Vec::new();
    for (expr, data) in body.exprs(db).iter() {
        let entries = match data.borrowed().to_opt() {
            Some(Expr::ArrayRep(_, len)) => {
                len.to_opt().zip(array_length_ty(db)).into_iter().collect()
            }
            Some(Expr::Path(Partial::Present(path))) => {
                let mut entries = segment_args(*path, body.scope(), true);
                entries.extend(explicit_args(expr, path.generic_args(db)));
                entries
            }
            Some(Expr::RecordInit(Partial::Present(path), _)) => {
                segment_args(*path, body.scope(), false)
            }
            Some(Expr::MethodCall(_, _, args, _)) => explicit_args(expr, *args),
            _ => Vec::new(),
        };
        found.extend(
            entries
                .into_iter()
                .map(|(body, expected)| (body, expected, Some(expr))),
        );
    }
    // A recv arm's variant path is resolved as the arm resolves it, which
    // finds no path when the arm's block doesn't resolve its msg.
    let recv_arm = match owner {
        BodyOwner::ContractRecvArm {
            contract,
            recv_idx,
            arm_idx,
        } => contract
            .recv_arm(db, recv_idx as usize, arm_idx as usize)
            .map(|arm| {
                let lookup = recv_arm_resolution(db, contract, recv_idx, arm_idx).lookup;
                (arm.pat, contract.scope(), lookup)
            }),
        _ => None,
    };
    for (pat_id, pat) in body.pats(db).iter() {
        if let Some((arm_pat, scope, lookup)) = recv_arm
            && pat_id == arm_pat
        {
            if let Some(lookup) = lookup {
                found.extend(
                    segment_args(lookup.path, scope, false)
                        .into_iter()
                        .map(|(body, expected)| (body, expected, None)),
                );
            }
            continue;
        }
        if let Some(
            Pat::Path(Partial::Present(path), _)
            | Pat::PathTuple(Partial::Present(path), _)
            | Pat::Record(Partial::Present(path), _),
        ) = pat.borrowed().to_opt()
        {
            found.extend(
                segment_args(*path, body.scope(), true)
                    .into_iter()
                    .map(|(body, expected)| (body, expected, None)),
            );
        }
    }
    // A body appears in one position, but two lookups can both find it.
    let mut seen = FxHashSet::default();
    found.retain(|(body, _, _)| seen.insert(*body));
    found
}

/// The types an impl's header instantiates: its self type and, for a trait
/// impl, the trait's arguments, in the impl's declaration coordinates.
fn header_types<'db>(db: &'db dyn HirAnalysisDb, item: ItemKind<'db>) -> Vec<TyId<'db>> {
    let mut tys: Vec<_> = impl_self_ty(db, item).into_iter().collect();
    if let ItemKind::ImplTrait(impl_trait) = item
        && let Some(inst) = impl_trait.trait_inst(db)
    {
        tys.extend(inst.args(db).iter().copied());
    }
    tys
}

/// The self type of an impl or trait impl, in its declaration coordinates.
fn impl_self_ty<'db>(db: &'db dyn HirAnalysisDb, item: ItemKind<'db>) -> Option<TyId<'db>> {
    match item {
        ItemKind::Impl(impl_) => Some(impl_.ty(db)),
        ItemKind::ImplTrait(impl_trait) => Some(impl_trait.ty(db)),
        _ => None,
    }
}

/// The header types of `func`'s parent in its declaration coordinates: an
/// impl's header, or a trait's `Self` and parameters.
fn declared_callee_headers<'db>(db: &'db dyn HirAnalysisDb, func: Func<'db>) -> Vec<TyId<'db>> {
    match func.scope().parent_item(db) {
        Some(ItemKind::Trait(trait_)) => trait_.params(db).to_vec(),
        Some(item) => header_types(db, item),
        None => Vec::new(),
    }
}

/// The header types a use of `func` with `args` instantiates: its impl's
/// header, or a trait method's `Self` and trait arguments. A header that
/// cannot be instantiated with `args` is an error, since dropping it would
/// skip the conditions it carries.
fn callee_headers<'db>(
    db: &'db dyn HirAnalysisDb,
    func: Func<'db>,
    args: &[TyId<'db>],
) -> Result<Vec<TyId<'db>>, SubstError<'db>> {
    let headers = declared_callee_headers(db, func);
    if headers.is_empty() {
        return Ok(headers);
    }
    let subst = CompleteSubst::for_owner(db, func.into(), args.to_vec())?;
    substitute_complete(db, headers, &subst)
}

/// The header types an associated constant path instantiates.
fn const_ref_headers<'db>(
    db: &'db dyn HirAnalysisDb,
    typed: &TypedBody<'db>,
    expr: ExprId,
) -> Option<Vec<TyId<'db>>> {
    match typed.expr_const_ref(expr)? {
        ConstRef::Const(_) => None,
        ConstRef::TraitConst { use_, .. } => Some(use_.inst().args(db).to_vec()),
        ConstRef::InherentConst {
            use_: reference, ..
        } => Some(vec![reference.receiver_ty()]),
    }
}

/// A use of an associated item enters the header types it instantiates, such
/// as `Bounded<0>` in `Bounded<0>::helper()`, which no written type or checked
/// expression may carry. A header type that a checked receiver, argument,
/// result, or called function value already carries was checked where that
/// value entered; any other is checked here.
fn check_entered_header<'db>(
    db: &'db dyn HirAnalysisDb,
    typed: &TypedBody<'db>,
    expr: ExprId,
    headers: Vec<TyId<'db>>,
    scope: ScopeId<'db>,
    written: &FxHashSet<TyId<'db>>,
    demands: &mut GenerationDemands,
) -> Option<TypeRequirementFailure<'db>> {
    let body = typed.body()?;
    let mut carried = vec![expr];
    match expr.data(db, body).borrowed().to_opt() {
        Some(Expr::Call(callee, call_args)) => {
            if typed.expr_binding(*callee).is_some() {
                carried.push(*callee);
            }
            carried.extend(call_args.iter().map(|arg| arg.expr));
        }
        Some(Expr::MethodCall(receiver, _, _, call_args)) => {
            carried.push(*receiver);
            carried.extend(call_args.iter().map(|arg| arg.expr));
        }
        _ => {}
    }
    // A function value's own type is not checked (see `check_body_requirements`),
    // so it carries its header types only once bound and used again.
    let carried: Vec<_> = carried
        .into_iter()
        .map(|carrier| (carrier, typed.expr_ty(db, carrier)))
        .filter(|&(carrier, ty)| carrier != expr || !is_function_ty(db, ty))
        .map(|(_, ty)| ty)
        .collect();
    let mut first_failure = None;
    for header in headers
        .into_iter()
        .filter(|&header| !carried.iter().any(|&ty| ty_mentions(db, ty, header)))
    {
        if let Some(failure) = check_type_requirements(db, header, scope, written, demands)
            && first_failure.is_none()
        {
            first_failure = Some(failure);
        }
    }
    first_failure
}

/// Whether `needle` occurs in `ty`.
fn ty_mentions<'db>(db: &'db dyn HirAnalysisDb, ty: TyId<'db>, needle: TyId<'db>) -> bool {
    ty == needle
        || ty
            .decompose_ty_app(db)
            .1
            .iter()
            .any(|&arg| ty_mentions(db, arg, needle))
}

/// An unmet requirement of a type application.
pub(super) struct TypeRequirementFailure<'db> {
    /// The failing application.
    ty: TyId<'db>,
    predicate: Body<'db>,
    failure: RequirementFailure,
}

/// Returns the first unmet requirement in `ty`. Failures of the
/// applications in `reported` were already reported where those types
/// entered, so the search continues past them.
fn check_type_requirements<'db>(
    db: &'db dyn HirAnalysisDb,
    ty: TyId<'db>,
    scope: ScopeId<'db>,
    reported: &FxHashSet<TyId<'db>>,
    demands: &mut GenerationDemands,
) -> Option<TypeRequirementFailure<'db>> {
    let mut first_failure = None;
    let _ = visit_type_applications(db, ty, &mut |ty| {
        if let Some(failure) = check_own_type_requirements(db, ty, scope, reported, demands)
            && first_failure.is_none()
        {
            first_failure = Some(failure);
        }
        Ok::<(), ()>(())
    });
    first_failure
}

/// The instances that admitting the ground type `ty` evaluates: for each
/// record or enum application in it, the declaration's ground predicates (as
/// `check_where_const_predicates` evaluates them) and its predicates that
/// mention parameters, with the arguments of the application (as
/// `check_own_type_requirements` evaluates them).
pub(crate) fn type_admission_instances<'db>(
    db: &'db dyn HirAnalysisDb,
    ty: TyId<'db>,
) -> Vec<SemanticInstance<'db>> {
    use crate::analysis::semantic::const_body_instance;
    let mut instances = Vec::new();
    let mut pending = std::collections::VecDeque::from([ty]);
    let mut visited_declarations = FxHashSet::default();
    while let Some(current) = pending.pop_front() {
        let _ = visit_type_applications(db, current, &mut |application| {
            let Some(declaration) = adt_declaration(db, application) else {
                return Ok::<(), ()>(());
            };
            for predicate in evaluated_const_predicates(db, declaration) {
                let owner = BodyOwner::const_predicate(db, predicate);
                instances.push(const_body_instance(db, owner, GenericSubst::none(db)));
            }
            let args = application.decompose_ty_app(db).1;
            let generic_owner = GenericParamOwner::from(declaration);
            if args.len() == collect_generic_params(db, generic_owner).params(db).len()
                && args.iter().all(|arg| !arg.has_var(db))
            {
                for &predicate in declaration.where_clause(db).const_predicates(db) {
                    if checked_at_uses(db, predicate) {
                        let owner = BodyOwner::const_predicate(db, predicate);
                        let subst = GenericSubst::for_body_owner(db, owner, args.to_vec());
                        instances.push(const_body_instance(db, owner, subst));
                    }
                }
            }
            if visited_declarations.insert(declaration) {
                for entry in written_types(db, declaration.into()) {
                    match entry {
                        WrittenEntry::ConstBodies(bodies, _) => {
                            for &(body, expected) in bodies {
                                let owner = BodyOwner::anon_const(body, expected);
                                if diags_allow_evaluation(db, &infer_body(db, owner).0) {
                                    instances.push(const_body_instance(
                                        db,
                                        owner,
                                        GenericSubst::none(db),
                                    ));
                                }
                            }
                        }
                        WrittenEntry::Type(written) => {
                            for &nested_ty in written
                                .lowered
                                .iter()
                                .chain(&written.requirements.applications)
                            {
                                pending.push_back(nested_ty);
                            }
                        }
                    }
                }
            }
            Ok(())
        });
    }
    instances
}

fn check_own_type_requirements<'db>(
    db: &'db dyn HirAnalysisDb,
    ty: TyId<'db>,
    scope: ScopeId<'db>,
    reported: &FxHashSet<TyId<'db>>,
    demands: &mut GenerationDemands,
) -> Option<TypeRequirementFailure<'db>> {
    let (base, args) = ty.decompose_ty_app(db);
    if reported.contains(&ty) {
        return None;
    }
    let TyData::TyBase(TyBase::Adt(adt)) = base.data(db) else {
        return None;
    };
    use crate::analysis::ty::adt_def::AdtRef;
    let (declaration, generic_owner, partially_applied) = match adt.adt_ref(db) {
        AdtRef::Struct(record) => (
            WhereClauseOwner::Struct(record),
            GenericParamOwner::Struct(record),
            RequirementFailure::PartiallyAppliedRecord,
        ),
        AdtRef::Enum(enum_) => (
            WhereClauseOwner::Enum(enum_),
            GenericParamOwner::Enum(enum_),
            RequirementFailure::PartiallyAppliedEnum,
        ),
    };
    let predicates = declaration.where_clause(db).const_predicates(db);
    if predicates.is_empty() {
        return None;
    }
    if args.len() != collect_generic_params(db, generic_owner).params(db).len() {
        return Some(TypeRequirementFailure {
            ty,
            predicate: predicates[0],
            failure: partially_applied,
        });
    }
    if args.iter().any(|arg| arg.has_var(db)) {
        return None;
    }
    let caller = premise_owner_in_scope(db, scope);
    let mut first_failure = None;
    for &predicate in predicates
        .iter()
        .filter(|&&predicate| checked_at_uses(db, predicate))
    {
        let discharged = discharge_requirement(db, declaration, predicate, args.to_vec(), caller);
        demands.extend(&discharged.demands);
        if first_failure.is_none()
            && let Discharge::Fails(failure) = discharged.outcome
        {
            first_failure = Some(TypeRequirementFailure {
                ty,
                predicate,
                failure,
            });
        }
    }
    first_failure
}

#[salsa::tracked(cycle_initial=requirement_cycle_initial)]
fn discharge_requirement<'db>(
    db: &'db dyn HirAnalysisDb,
    declaration: WhereClauseOwner<'db>,
    predicate: Body<'db>,
    args: Vec<TyId<'db>>,
    caller: Option<GenericParamOwner<'db>>,
) -> DischargedRequirement {
    let formation = check_predicate_formation(db, predicate);
    let mut demands = formation.demands.clone();
    let finish = |outcome, demands| DischargedRequirement { outcome, demands };
    let typed = match &formation.status {
        FormationStatus::WellFormed(typed) => typed,
        FormationStatus::IllFormed => {
            return finish(
                Discharge::Fails(RequirementFailure::NotEstablished),
                demands,
            );
        }
        FormationStatus::Recursive => {
            return finish(Discharge::Fails(RequirementFailure::Recursive), demands);
        }
    };
    let not_instantiable = Discharge::Fails(RequirementFailure::NotInstantiable);
    // The use's arguments name the caller's parameters as its body and
    // assumptions do; premises are stated over the caller's full parameter
    // list instead.
    let use_args = args.clone();
    let args = match caller {
        Some(caller) => match caller_args(db, caller, args) {
            Ok(args) => args,
            Err(_) => return finish(not_instantiable, demands),
        },
        None => args,
    };
    let Ok(subst) = requirement_subst(db, declaration, &args) else {
        return finish(not_instantiable, demands);
    };
    // The use leaves the predicate generic when an argument for one of the
    // parameters it mentions still mentions a parameter.
    let mut symbolic = false;
    for &param in predicate_params(db, predicate) {
        let Ok(arg) = substitute_complete(db, param, &subst) else {
            return finish(not_instantiable, demands);
        };
        symbolic |= arg.has_param(db);
    }
    if symbolic {
        // Arguments that mention the caller's parameters may still decide
        // the predicate, when its value does not depend on them: evaluated
        // under the caller's assumptions, a value decides it, and only a
        // blocked evaluation needs a premise.
        if let Some(caller) = caller {
            let owner = BodyOwner::const_predicate(db, predicate);
            let impl_env = ImplEnv::new(
                db,
                caller.scope(),
                constraints_for(db, ItemKind::from(caller)),
                Vec::new(),
            );
            let subst = GenericSubst::for_body_owner(db, owner, use_args);
            let eval_key = SemanticInstanceKey::of(
                db,
                owner,
                subst,
                EffectProviderSubst::empty(db),
                impl_env,
                EvidenceList::none(db),
            );
            demands.extend(
                &crate::analysis::ty::trait_resolution::generation::evaluation_demands(
                    db, eval_key,
                ),
            );
            match condition_outcome_in(db, owner, subst, impl_env) {
                ConditionOutcome::True => return finish(Discharge::Holds, demands),
                ConditionOutcome::False => {
                    return finish(Discharge::Fails(RequirementFailure::False), demands);
                }
                ConditionOutcome::NotBool
                | ConditionOutcome::Blocked(_)
                | ConditionOutcome::Failed(_) => {}
            }
        }
        let Ok(key) = predicate_key(db, predicate, typed, &subst) else {
            return finish(not_instantiable, demands);
        };
        if let (Some(key), Some(caller)) = (&key, caller) {
            let Ok(premises) = caller_premises(db, caller) else {
                return finish(not_instantiable, demands);
            };
            for (premise, premise_subst) in premises {
                let premise_formation = check_predicate_formation(db, premise);
                demands.extend(&premise_formation.demands);
                let Some(premise_typed) = premise_formation.well_formed() else {
                    continue;
                };
                let Ok(premise_key) = predicate_key(db, premise, premise_typed, &premise_subst)
                else {
                    return finish(not_instantiable, demands);
                };
                if premise_key.as_ref() == Some(key) {
                    return finish(Discharge::Holds, demands);
                }
            }
        }
        return finish(
            Discharge::Fails(if key.is_some() {
                RequirementFailure::NoMatchingPremise
            } else {
                RequirementFailure::NotForwardable
            }),
            demands,
        );
    }
    let owner = BodyOwner::const_predicate(db, predicate);
    let subst = GenericSubst::for_body_owner(db, owner, args);
    let instance = crate::analysis::semantic::const_body_instance(db, owner, subst);
    demands.extend(
        &crate::analysis::ty::trait_resolution::generation::evaluation_demands(
            db,
            instance.key(db),
        ),
    );
    let outcome = match condition_outcome(db, owner, subst) {
        ConditionOutcome::True => Discharge::Holds,
        ConditionOutcome::False => Discharge::Fails(RequirementFailure::False),
        ConditionOutcome::NotBool | ConditionOutcome::Blocked(_) => {
            Discharge::Fails(RequirementFailure::NotEstablished)
        }
        ConditionOutcome::Failed(cause) => {
            Discharge::Fails(RequirementFailure::from_evaluation(&cause))
        }
    };
    finish(outcome, demands)
}

// A requirement reached again while it is being discharged depends on itself.
fn requirement_cycle_initial<'db>(
    _db: &'db dyn HirAnalysisDb,
    _: salsa::Id,
    _declaration: WhereClauseOwner<'db>,
    _predicate: Body<'db>,
    _args: Vec<TyId<'db>>,
    _caller: Option<GenericParamOwner<'db>>,
) -> DischargedRequirement {
    DischargedRequirement {
        outcome: Discharge::Fails(RequirementFailure::Recursive),
        demands: GenerationDemands::default(),
    }
}

// A predicate reached again while its formation is checked depends on
// itself.
fn formation_cycle_initial<'db>(
    _db: &'db dyn HirAnalysisDb,
    _: salsa::Id,
    body: Body<'db>,
) -> PredicateFormation<'db> {
    PredicateFormation {
        diags: vec![BodyDiag::RecursiveConstRequirement(body.span().into()).into()],
        status: FormationStatus::Recursive,
        demands: GenerationDemands::default(),
    }
}
/// The assumptions a type written at `scope` is lowered with.
fn assumptions_at<'db>(db: &'db dyn HirAnalysisDb, scope: ScopeId<'db>) -> PredicateListId<'db> {
    constraints_for(db, enclosing_item(db, scope))
}

/// The item `scope` is in, outside any body.
fn enclosing_item<'db>(db: &'db dyn HirAnalysisDb, scope: ScopeId<'db>) -> ItemKind<'db> {
    let mut enclosing = scope;
    while matches!(enclosing.item(), ItemKind::Body(_)) {
        let Some(parent) = enclosing.parent(db) else {
            break;
        };
        enclosing = parent;
    }
    enclosing.item()
}

/// The applications that the types written in `owner`'s signature and body
/// carry, as `written_types` lists them for `written_type_check`. That check
/// reports a written type's unmet requirement where the type is written, so a
/// path or expression that carries the same application does not report it
/// again.
fn written_applications<'db>(
    db: &'db dyn HirAnalysisDb,
    owner: BodyOwner<'db>,
) -> FxHashSet<TyId<'db>> {
    fn examined<'db>(db: &'db dyn HirAnalysisDb, ty: TyId<'db>, found: &mut FxHashSet<TyId<'db>>) {
        if found.insert(ty) {
            for &arg in ty.decompose_ty_app(db).1 {
                examined(db, arg, found);
            }
        }
    }
    let signature = match owner {
        BodyOwner::Func(func, _) => Some(ItemKind::Func(func)),
        BodyOwner::Const(const_) => Some(ItemKind::Const(const_)),
        _ => None,
    };
    let mut found = FxHashSet::default();
    for item in signature
        .into_iter()
        .chain(owner.body(db).map(ItemKind::Body))
    {
        for entry in written_types(db, item) {
            if let WrittenEntry::Type(written) = entry {
                for &ty in written
                    .lowered
                    .iter()
                    .chain(&written.requirements.applications)
                {
                    examined(db, ty, &mut found);
                }
            }
        }
    }
    found
}

/// Check every authored type position, including unused defaults and aliases,
/// and the anonymous constants written directly in types and trait
/// references. Each item and body of the module is checked on its own
/// (`written_type_check`). Inferred expression types are checked separately
/// after body inference.
pub(crate) fn check_declared_type_requirements<'db>(
    db: &'db dyn HirAnalysisDb,
    top_mod: crate::hir_def::TopLevelMod<'db>,
) -> Vec<FuncBodyDiag<'db>> {
    top_mod
        .all_items(db)
        .iter()
        .flat_map(|&item| written_type_check(db, item).iter().cloned())
        .collect()
}

/// A position in an item or body that `written_type_check` checks, in the
/// order it checks them.
#[derive(Debug, Clone, PartialEq, Eq, SalsaValue)]
enum WrittenEntry<'db> {
    /// Anonymous constants written in a type or trait reference, each with
    /// the type its position checks it against.
    ConstBodies(Vec<(Body<'db>, TyId<'db>)>, Option<ExprId>),
    /// A written type, listed after the types nested in it.
    Type(WrittenType<'db>),
}

#[derive(Debug, Clone, PartialEq, Eq, SalsaValue)]
struct WrittenType<'db> {
    syntax: crate::hir_def::TypeId<'db>,
    span: DynLazySpan<'db>,
    scope: ScopeId<'db>,
    /// Its lowering, unless that is invalid.
    lowered: Option<TyId<'db>>,
    /// What the segments of its path require.
    requirements: PathRequirements<'db>,
    /// Whether it is in an argument its alias drops, which no expansion
    /// holds for its position to check.
    dropped: bool,
    /// The index of the first entry nested in this type.
    nested_from: usize,
    /// The innermost expression of the body it is written in, if any: the
    /// choices in force there are those of that expression.
    expr: Option<ExprId>,
}

#[salsa::interned]
struct WrittenTypeRegion<'db> {
    #[returns(copy)]
    item: ItemKind<'db>,
}

/// The types written in `item` itself, and the anonymous constants written
/// in them. An item or body nested in it is a region of its own, since
/// `TopLevelMod::all_items` lists every item and body of a module, including
/// the default of a const parameter. Listing them only lowers types, so a
/// body's requirement check can read the list while a requirement is being
/// discharged; `written_type_check` discharges.
fn written_types<'db>(db: &'db dyn HirAnalysisDb, item: ItemKind<'db>) -> &'db [WrittenEntry<'db>] {
    written_types_query(db, WrittenTypeRegion::new(db, item))
}

pub(crate) fn written_const_bodies_of<'db>(
    db: &'db dyn HirAnalysisDb,
    item: ItemKind<'db>,
) -> Vec<(Body<'db>, TyId<'db>)> {
    let mut bodies = Vec::new();
    for entry in written_types(db, item) {
        if let WrittenEntry::ConstBodies(found, _) = entry {
            for &(body, expected) in found {
                if !bodies.contains(&(body, expected)) {
                    bodies.push((body, expected));
                }
            }
        }
    }
    bodies
}

#[salsa::tracked]
fn written_types_query<'db>(
    db: &'db dyn HirAnalysisDb,
    region: WrittenTypeRegion<'db>,
) -> Vec<WrittenEntry<'db>> {
    use crate::hir_def::{TraitRefId, TypeKind};
    use crate::span::types::LazyTySpan;
    use crate::visitor::{
        Visitor, VisitorCtxt,
        prelude::{
            LazyBodySpan, LazyExprSpan, LazyGenericArgListSpan, LazyGenericArgSpan, LazyItemSpan,
            LazyTraitRefSpan,
        },
        walk_body, walk_expr, walk_generic_arg, walk_generic_arg_list, walk_item, walk_path,
        walk_trait_ref, walk_type,
    };
    struct Collector<'db> {
        db: &'db dyn HirAnalysisDb,
        root: ItemKind<'db>,
        entries: Vec<WrittenEntry<'db>>,
        /// Type parameter defaults, and how deep the walk is inside one.
        /// `check_generic_default_bodies` owns the anonymous constants there,
        /// and finds them with the same rule (`written_type_const_args`).
        defaults: FxHashSet<crate::hir_def::TypeId<'db>>,
        default_depth: usize,
        /// The arguments of the alias path being walked, each with whether
        /// the alias drops it, and how deep the walk is inside one dropped.
        alias_args: Option<(GenericArgListId<'db>, Vec<bool>)>,
        dropped_depth: usize,
        /// The expressions enclosing the position being walked.
        exprs: Vec<ExprId>,
    }
    impl<'db> Visitor<'db> for Collector<'db> {
        // Nested items and bodies are their own regions.
        fn visit_item(
            &mut self,
            ctxt: &mut VisitorCtxt<'db, LazyItemSpan<'db>>,
            item: ItemKind<'db>,
        ) {
            if item == self.root {
                walk_item(self, ctxt, item);
            }
        }

        fn visit_body(&mut self, ctxt: &mut VisitorCtxt<'db, LazyBodySpan<'db>>, body: Body<'db>) {
            if ItemKind::Body(body) == self.root {
                walk_body(self, ctxt, body);
            }
        }

        // The types written in a module's `with` operands are checked where
        // they are written, as the types of an operand of a block are.
        fn visit_with_item(
            &mut self,
            ctxt: &mut VisitorCtxt<'db, crate::visitor::prelude::LazyWithItemSpan<'db>>,
            with: crate::hir_def::WithItem<'db>,
        ) {
            for (idx, operand) in with.operands(self.db).iter().enumerate() {
                let Some(path) = operand.path.to_opt() else {
                    continue;
                };
                let mut operand_ctxt = VisitorCtxt::new(
                    self.db,
                    ctxt.scope(),
                    with.span().operands().operand(idx).path(),
                );
                walk_path(self, &mut operand_ctxt, path);
            }
        }

        fn visit_generic_param(
            &mut self,
            ctxt: &mut VisitorCtxt<'db, crate::visitor::prelude::LazyGenericParamSpan<'db>>,
            param: &crate::hir_def::GenericParam<'db>,
        ) {
            if let crate::hir_def::GenericParam::Type(param) = param
                && let Some(default) = param.default_ty
            {
                self.defaults.insert(default);
            }
            crate::visitor::walk_generic_param(self, ctxt, param);
        }

        fn visit_trait_ref(
            &mut self,
            ctxt: &mut VisitorCtxt<'db, LazyTraitRefSpan<'db>>,
            trait_ref: TraitRefId<'db>,
        ) {
            if let Some(path) = trait_ref.path(self.db).to_opt()
                && self.default_depth == 0
            {
                let scope = ctxt.scope();
                let bodies =
                    trait_ref_const_args(self.db, path, scope, assumptions_at(self.db, scope));
                if !bodies.is_empty() {
                    self.entries.push(WrittenEntry::ConstBodies(
                        bodies,
                        self.exprs.last().copied(),
                    ));
                }
            }
            walk_trait_ref(self, ctxt, trait_ref);
        }

        fn visit_ty(
            &mut self,
            ctxt: &mut VisitorCtxt<'db, LazyTySpan<'db>>,
            hir_ty: crate::hir_def::TypeId<'db>,
        ) {
            let scope = ctxt.scope();
            let span = ctxt.span().map(Into::into);
            self.written_type(hir_ty, scope, span, TypePosition::Type, |this| {
                walk_type(this, ctxt, hir_ty)
            });
        }

        // A type argument is lowered as the constant its path names, if it
        // names one (`lower_generic_arg_list`).
        fn visit_generic_arg(
            &mut self,
            ctxt: &mut VisitorCtxt<'db, LazyGenericArgSpan<'db>>,
            arg: &GenericArg<'db>,
        ) {
            let (GenericArg::Type(type_arg), Some(span)) = (arg, ctxt.span()) else {
                return walk_generic_arg(self, ctxt, arg);
            };
            let Some(hir_ty) = type_arg.ty.to_opt() else {
                return;
            };
            let scope = ctxt.scope();
            let span = span.into_type_arg().ty();
            let mut ty_ctxt = VisitorCtxt::new(self.db, scope, span.clone());
            self.written_type(
                hir_ty,
                scope,
                Some(span.into()),
                TypePosition::GenericArg,
                |this| walk_type(this, &mut ty_ctxt, hir_ty),
            );
        }

        fn visit_generic_arg_list(
            &mut self,
            ctxt: &mut VisitorCtxt<'db, LazyGenericArgListSpan<'db>>,
            args: GenericArgListId<'db>,
        ) {
            let alias_args = self
                .alias_args
                .take_if(|(alias_args, _)| *alias_args == args);
            let (Some((_, dropped)), Some(span)) = (alias_args, ctxt.span()) else {
                return walk_generic_arg_list(self, ctxt, args);
            };
            for (idx, arg) in args.data(self.db).iter().enumerate() {
                let in_dropped = dropped.get(idx).copied().unwrap_or_default();
                self.dropped_depth += usize::from(in_dropped);
                let mut arg_ctxt = VisitorCtxt::new(self.db, ctxt.scope(), span.clone().arg(idx));
                self.visit_generic_arg(&mut arg_ctxt, arg);
                self.dropped_depth -= usize::from(in_dropped);
            }
        }

        // A `with` key is a type written in the body, whose paths are
        // resolved like any other written type's.
        fn visit_expr(
            &mut self,
            ctxt: &mut VisitorCtxt<'db, LazyExprSpan<'db>>,
            expr: ExprId,
            expr_data: &Expr<'db>,
        ) {
            if let Expr::With(bindings, _) = expr_data {
                for (idx, binding) in bindings.iter().enumerate() {
                    let Some(Partial::Present(key)) = binding.key_path else {
                        continue;
                    };
                    let hir_ty =
                        crate::hir_def::TypeId::new(self.db, TypeKind::Path(Partial::Present(key)));
                    let span = LazyExprSpan::new(ctxt.body(), expr)
                        .into_with_expr()
                        .params()
                        .param(idx)
                        .path();
                    let mut key_ctxt = VisitorCtxt::new(self.db, ctxt.scope(), span.clone());
                    self.written_type(
                        hir_ty,
                        ctxt.scope(),
                        Some(span.into()),
                        TypePosition::Type,
                        |this| walk_path(this, &mut key_ctxt, key),
                    );
                }
            }
            self.exprs.push(expr);
            walk_expr(self, ctxt, expr);
            self.exprs.pop();
        }
    }
    impl<'db> Collector<'db> {
        /// Lists a written type at `span`, written at `position`: the
        /// anonymous constants written in it, then the types nested in it,
        /// which `walk_nested` visits, then the type itself.
        fn written_type(
            &mut self,
            hir_ty: crate::hir_def::TypeId<'db>,
            scope: ScopeId<'db>,
            span: Option<DynLazySpan<'db>>,
            position: TypePosition,
            walk_nested: impl FnOnce(&mut Self),
        ) {
            let db = self.db;
            let assumptions = assumptions_at(db, scope);
            // What a path requires is read from the resolutions its lowering
            // used for its segments. A path of two or more segments passes
            // through types that its lowering does not hold. A one-segment
            // path lowers to what it resolves to, and its arguments are
            // written types or anonymous constants of their own, so it
            // requires no more than the bounds of the alias it may name: its
            // own last resolution, the one its lowering kept. An alias's
            // arguments are checked after expansion or as constants
            // (`written_const_args`).
            let (ty, resolutions) = match hir_ty.data(db) {
                TypeKind::Path(Partial::Present(path)) => {
                    let (ty, resolutions) = lower_hir_ty_with_resolutions(
                        db,
                        hir_ty,
                        scope,
                        assumptions,
                        position,
                        ConstBodyLowering::Eager,
                    );
                    let resolutions = if path.len(db) > 1 {
                        resolutions
                    } else {
                        let own = resolutions
                            .into_iter()
                            .rfind(|(resolved, _)| resolved == path);
                        own.into_iter().collect()
                    };
                    (ty, resolutions)
                }
                _ => (lower_hir_ty(db, hir_ty, scope, assumptions), Vec::new()),
            };
            let mut requirements = PathRequirements::default();
            for (_, res) in &resolutions {
                requirements.add(db, res);
            }
            let in_default = self.defaults.contains(&hir_ty);
            self.default_depth += usize::from(in_default);
            let nested_from = self.entries.len();
            if self.default_depth == 0 {
                let bodies = written_const_args(db, hir_ty, scope, assumptions);
                if !bodies.is_empty() {
                    self.entries.push(WrittenEntry::ConstBodies(
                        bodies,
                        self.exprs.last().copied(),
                    ));
                }
            }
            let alias_args = match hir_ty.data(db) {
                TypeKind::Path(Partial::Present(path)) => match resolutions
                    .iter()
                    .rev()
                    .find_map(|(resolved, res)| (resolved == path).then_some(res))
                {
                    Some(PathRes::TyAlias(alias, ..)) => {
                        let expansion = *alias.alias_to.skip_binder();
                        let dropped = alias
                            .params(db)
                            .iter()
                            .map(|&param| !mentions_ty(db, expansion, param))
                            .collect();
                        Some((path.generic_args(db), dropped))
                    }
                    _ => None,
                },
                _ => None,
            };
            let enclosing_alias_args = std::mem::replace(&mut self.alias_args, alias_args);
            walk_nested(self);
            self.alias_args = enclosing_alias_args;
            if let Some(span) = span {
                self.entries.push(WrittenEntry::Type(WrittenType {
                    syntax: hir_ty,
                    span,
                    scope,
                    lowered: (!ty.has_invalid(db)).then_some(ty),
                    requirements,
                    dropped: self.dropped_depth > 0,
                    nested_from,
                    expr: self.exprs.last().copied(),
                }));
            }
            self.default_depth -= usize::from(in_default);
        }
    }
    let root = region.item(db);
    let mut collector = Collector {
        db,
        root,
        entries: Vec::new(),
        defaults: FxHashSet::default(),
        default_depth: 0,
        alias_args: None,
        dropped_depth: 0,
        exprs: Vec::new(),
    };
    collector.visit_item(&mut VisitorCtxt::with_item(db, root), root);
    collector.entries
}

/// The unmet requirements of the types and anonymous constants written in
/// `item` itself (`written_types`), each reported where it is written. A
/// type's nested types are checked first. A failure one of them reported
/// entered there, so the enclosing type does not repeat it; a failure
/// reachable only through an alias expansion, or through a type its paths
/// pass through, is reported at the enclosing type.
fn written_type_check<'db>(
    db: &'db dyn HirAnalysisDb,
    item: ItemKind<'db>,
) -> &'db Vec<FuncBodyDiag<'db>> {
    written_type_check_query(db, WrittenTypeRegion::new(db, item))
}

#[salsa::tracked]
fn written_type_check_query<'db>(
    db: &'db dyn HirAnalysisDb,
    region: WrittenTypeRegion<'db>,
) -> Vec<FuncBodyDiag<'db>> {
    let entries = written_types(db, region.item(db));
    let in_framed_body = matches!(
        region.item(db),
        ItemKind::Body(body) if module_with::scope_choices(db, body.scope()).is_some()
    );
    let solve_cx = |scope| {
        TraitSolveCx::new(db, scope, Tier::All)
            .with_assumptions(param_env(db, enclosing_item(db, scope)))
    };
    let ill_formed_diag = |span: &DynLazySpan<'db>, wf| match wf {
        WellFormedness::IllFormed { goal, subgoal } => Some(FuncBodyDiag::Ty(
            TraitConstraintDiag::TraitBoundNotSat {
                span: span.clone(),
                primary_goal: goal,
                unsat_subgoal: subgoal,
                required_by: None,
            }
            .into(),
        )),
        WellFormedness::WellFormed | WellFormedness::Pending(_) => None,
    };
    let mut diags = Vec::new();
    // The failing application and alias bound each entry reported, if any.
    let mut reported: Vec<Option<TyId<'db>>> = Vec::with_capacity(entries.len());
    let mut reported_bounds: Vec<Option<TraitInstId<'db>>> = Vec::with_capacity(entries.len());
    // Whether each entry reported itself ill-formed.
    let mut ill_formed: Vec<bool> = Vec::with_capacity(entries.len());
    // Whether each entry reported a chosen implementation read.
    let mut choice_reported: Vec<bool> = Vec::with_capacity(entries.len());
    for entry in entries {
        // A type in an argument its alias drops is checked for its bounds
        // here, where it is written, once for the innermost one that fails.
        ill_formed.push(match entry {
            WrittenEntry::Type(written)
                if written.dropped && !ill_formed[written.nested_from..].contains(&true) =>
            {
                let diag = written.lowered.and_then(|ty| {
                    ill_formed_diag(&written.span, check_ty_wf(db, solve_cx(written.scope), ty))
                });
                let found = diag.is_some();
                diags.extend(diag);
                found
            }
            _ => false,
        });
        // A use of an alias meets the bounds of its parameters, as a use of a
        // struct does. Its requirements are checked once they hold.
        let (report, bound, reported_choice) = match entry {
            WrittenEntry::ConstBodies(bodies, _) => {
                let mut has_choice_diag = false;
                for &(body, expected) in bodies {
                    let body_diags = anon_const_position_check(db, body, expected).diags;
                    has_choice_diag |= body_diags.iter().any(|diag| {
                        matches!(diag, FuncBodyDiag::Body(BodyDiag::ChosenTypeRead { .. }))
                    });
                    diags.extend(body_diags);
                }
                (None, None, has_choice_diag)
            }
            WrittenEntry::Type(written) => {
                let nested_bounds: FxHashSet<_> = reported_bounds[written.nested_from..]
                    .iter()
                    .flatten()
                    .copied()
                    .collect();
                let unmet_bound = written
                    .requirements
                    .bounds
                    .iter()
                    .filter(|bound| !nested_bounds.contains(bound))
                    .find_map(|&bound| {
                        let wf = check_goals_wf(db, solve_cx(written.scope), &[bound]);
                        Some((bound, ill_formed_diag(&written.span, wf)?))
                    });
                let (report, bound) = if let Some((bound, diag)) = unmet_bound {
                    diags.push(diag);
                    (None, Some(bound))
                } else {
                    let nested: FxHashSet<_> = reported[written.nested_from..]
                        .iter()
                        .flatten()
                        .copied()
                        .collect();
                    let mut ignored_demands = GenerationDemands::default();
                    let unmet = written
                        .lowered
                        .and_then(|ty| {
                            check_type_requirements(
                                db,
                                ty,
                                written.scope,
                                &nested,
                                &mut ignored_demands,
                            )
                        })
                        .or_else(|| {
                            written
                                .requirements
                                .applications
                                .iter()
                                .find_map(|&application| {
                                    check_path_application(
                                        db,
                                        application,
                                        written.scope,
                                        &nested,
                                        &mut ignored_demands,
                                    )
                                })
                        });
                    let report = unmet.map(|unmet| {
                        diags.push(unmet_requirement_diag(
                            written.span.clone(),
                            unmet.predicate,
                            unmet.failure,
                            None,
                        ));
                        unmet.ty
                    });
                    (report, None)
                };
                let reported_choice = if !choice_reported[written.nested_from..].contains(&true) {
                    let assumptions = assumptions_at(db, written.scope);
                    let deferred = super::super::ty_lower::lower_hir_ty_deferred(
                        db,
                        written.syntax,
                        written.scope,
                        assumptions,
                    );
                    let cx = TraitSolveCx::new(db, written.scope, Tier::All)
                        .with_assumptions(assumptions);
                    // A body of a framed module reports what its types read of
                    // the frame itself (`check_body_requirements`).
                    let read =
                        type_choice_read(db, deferred, cx, &mut GenerationDemands::default())
                            .or_else(|| {
                                (!in_framed_body)
                                    .then(|| frame_dependent_const(db, deferred, true))
                                    .flatten()
                            });
                    if let Some(goal) = read {
                        diags.push(
                            BodyDiag::ChosenTypeRead {
                                primary: written.span.clone(),
                                goal,
                            }
                            .into(),
                        );
                        true
                    } else {
                        false
                    }
                } else {
                    false
                };
                (report, bound, reported_choice)
            }
        };
        reported.push(report);
        reported_bounds.push(bound);
        choice_reported.push(reported_choice);
    }
    diags
}

/// The anonymous constants written in `hir_ty` and in every type and trait
/// reference nested in it, each with the type its position checks it
/// against. This is the rule `written_types` applies to each type and trait
/// reference it lists (`written_const_args`, `trait_ref_const_args`), for a
/// type parameter's default, whose declaration check owns its constants
/// (`check_generic_default_bodies`). A default's lowering does not hold every
/// constant written in it: an alias can drop one, and a qualifier such as
/// `Holder<{ n }>` in `Holder<{ n }>::Out` may only select an impl.
pub(super) fn written_type_const_args<'db>(
    db: &'db dyn HirAnalysisDb,
    hir_ty: crate::hir_def::TypeId<'db>,
    span: crate::span::types::LazyTySpan<'db>,
    scope: ScopeId<'db>,
    assumptions: PredicateListId<'db>,
) -> Vec<(Body<'db>, TyId<'db>)> {
    use crate::hir_def::TraitRefId;
    use crate::span::types::LazyTySpan;
    use crate::visitor::{
        Visitor, VisitorCtxt,
        prelude::{LazyBodySpan, LazyTraitRefSpan},
        walk_trait_ref, walk_type,
    };
    struct Finder<'db> {
        db: &'db dyn HirAnalysisDb,
        assumptions: PredicateListId<'db>,
        found: Vec<(Body<'db>, TyId<'db>)>,
    }
    impl<'db> Visitor<'db> for Finder<'db> {
        fn visit_ty(
            &mut self,
            ctxt: &mut VisitorCtxt<'db, LazyTySpan<'db>>,
            hir_ty: crate::hir_def::TypeId<'db>,
        ) {
            self.found.extend(written_const_args(
                self.db,
                hir_ty,
                ctxt.scope(),
                self.assumptions,
            ));
            walk_type(self, ctxt, hir_ty);
        }

        fn visit_trait_ref(
            &mut self,
            ctxt: &mut VisitorCtxt<'db, LazyTraitRefSpan<'db>>,
            trait_ref: TraitRefId<'db>,
        ) {
            if let Some(path) = trait_ref.path(self.db).to_opt() {
                self.found.extend(trait_ref_const_args(
                    self.db,
                    path,
                    ctxt.scope(),
                    self.assumptions,
                ));
            }
            walk_trait_ref(self, ctxt, trait_ref);
        }

        // An anonymous constant's own body is checked as that constant.
        fn visit_body(&mut self, _: &mut VisitorCtxt<'db, LazyBodySpan<'db>>, _: Body<'db>) {}
    }
    let mut finder = Finder {
        db,
        assumptions,
        found: Vec::new(),
    };
    finder.visit_ty(&mut VisitorCtxt::new(db, scope, span), hir_ty);
    finder.found
}

/// The anonymous constants passed to the segments of a trait reference's
/// path, such as `{ n }` in `Tr<{ n }>`, each with the type of the parameter
/// it is passed to (`segment_const_args`).
fn trait_ref_const_args<'db>(
    db: &'db dyn HirAnalysisDb,
    path: PathId<'db>,
    scope: ScopeId<'db>,
    assumptions: PredicateListId<'db>,
) -> Vec<(Body<'db>, TyId<'db>)> {
    if path_const_bodies(db, path).is_empty() {
        return Vec::new();
    }
    let lowering_cx = LoweringContext::deferred().recording_resolutions();
    let _ = resolve_path_with_minter(db, path, scope, assumptions, false, &lowering_cx);
    segment_const_args(db, path, &lowering_cx.into_resolutions())
}

/// The anonymous constants written directly in `hir_ty`, each with the type
/// its position checks it against: an array's length, or the arguments of its
/// path's segments (`segment_const_args`).
fn written_const_args<'db>(
    db: &'db dyn HirAnalysisDb,
    hir_ty: crate::hir_def::TypeId<'db>,
    scope: ScopeId<'db>,
    assumptions: PredicateListId<'db>,
) -> Vec<(Body<'db>, TyId<'db>)> {
    use crate::hir_def::TypeKind;
    match hir_ty.data(db) {
        TypeKind::Array(_, Partial::Present(len)) => array_length_ty(db)
            .map(|expected| (*len, expected))
            .into_iter()
            .collect(),
        TypeKind::Path(Partial::Present(path)) if !path_const_bodies(db, *path).is_empty() => {
            let (_, resolutions) = lower_hir_ty_with_resolutions(
                db,
                hir_ty,
                scope,
                assumptions,
                TypePosition::Type,
                ConstBodyLowering::Deferred,
            );
            segment_const_args(db, *path, &resolutions)
        }
        _ => Vec::new(),
    }
}

/// Until type normalization consumes evidence, a written type cannot request
/// a lexical dictionary. Deferred type constants retain the checked uses and
/// substitutions needed here, including aliases, without evaluating source.
///
/// The proofs asked for under the choices may stop on generation requests; those
/// and the demands of the constant bodies read are left in `demands`.
fn type_choice_read<'db>(
    db: &'db dyn HirAnalysisDb,
    ty: TyId<'db>,
    cx: TraitSolveCx<'db>,
    demands: &mut GenerationDemands,
) -> Option<TraitInstId<'db>> {
    use crate::analysis::ty::{
        const_ty::{ConstCaptureEnv, ConstTyData, ConstTyId},
        evidence::{ProofOutcome, prove_outcome},
        visitor::{TyVisitable, TyVisitor, walk_const_ty},
    };
    struct Reads<'db, 'a> {
        db: &'db dyn HirAnalysisDb,
        cx: TraitSolveCx<'db>,
        found: Option<TraitInstId<'db>>,
        seen: FxHashSet<ConstTyId<'db>>,
        demands: &'a mut GenerationDemands,
    }
    impl<'db> Reads<'db, '_> {
        fn goal_in(
            &mut self,
            cx: TraitSolveCx<'db>,
            goal: TraitInstId<'db>,
            prove: impl FnOnce(&'db dyn HirAnalysisDb) -> ProofOutcome<'db>,
        ) {
            let db = self.db;
            if self.found.is_some() || cx.choices().is_none() {
                return;
            }
            let outcome = prove(db);
            self.demands.requests(db, outcome.request());
            if outcome.reads_named_choice(db, cx, goal) {
                self.found = Some(goal);
            }
        }
        fn body(&mut self, body: Body<'db>, expected: TyId<'db>, capture: &ConstCaptureEnv<'db>) {
            let typed = &infer_body(self.db, BodyOwner::anon_const(body, expected)).1;
            self.demands.extend(typed.generation_demands());
            if self.cx.choices().is_none() && !typed.has_chosen_impls() {
                return;
            }
            for expr in body.exprs(self.db).keys() {
                let choices = match (self.cx.choices(), typed.expr_choices(expr)) {
                    (None, choices) | (choices, None) => choices,
                    (Some(outer), Some(inner)) => Some(outer.concatenate(self.db, inner)),
                };
                if choices.is_none() {
                    continue;
                }
                let cx = self.cx.with_choices(choices);
                if let Some(callable) = typed.callable_expr(expr) {
                    let mut callable = capture.specialize(self.db, callable.clone());
                    if let Some(goal) = callable.trait_inst() {
                        self.goal_in(cx, goal, |db| prove_outcome(db, cx, goal));
                    }
                    let effect_args = capture.specialize(
                        self.db,
                        typed.call_effect_args(expr).unwrap_or(&[]).to_vec(),
                    );
                    let (_, requests) = callable.record_bound_evidence(self.db, cx, &effect_args);
                    let unavailable = if requests.is_empty() {
                        ProofOutcome::Unavailable
                    } else {
                        ProofOutcome::Deferred
                    };
                    self.demands.requests(self.db, requests);
                    if let (CallableDef::Func(func), Some(proofs)) =
                        (callable.callable_def(), callable.bound_evidence())
                        && let Ok(subst) = CompleteSubst::for_owner(
                            self.db,
                            func.into(),
                            callable.generic_args().to_vec(),
                        )
                    {
                        for (index, &bound) in func_signature(self.db, func, None)
                            .list(self.db)
                            .iter()
                            .enumerate()
                        {
                            if let Ok(goal) = substitute_complete(self.db, bound, &subst) {
                                self.goal_in(cx, goal, |db| {
                                    proofs
                                        .get(db, index)
                                        .map_or(unavailable, ProofOutcome::Proven)
                                });
                            }
                        }
                    }
                }
                if let Some(reference) = typed.expr_const_ref(expr)
                    && let ConstRef::TraitConst { use_, .. } =
                        capture.specialize(self.db, reference)
                {
                    let goal = use_.inst();
                    self.goal_in(cx, goal, |db| prove_outcome(db, cx, goal));
                }
                // An inherent constant's value is checked under its
                // implementation's bounds, which the use proves.
                if let Some(reference) = typed.expr_const_ref(expr)
                    && let ConstRef::InherentConst { use_, .. } =
                        capture.specialize(self.db, reference)
                    && let Some((const_body, impl_args)) =
                        crate::analysis::ty::const_ty::inherent_const_body_and_impl_args(
                            self.db,
                            use_.impl_(),
                            use_.receiver_ty(),
                            use_.name(),
                        )
                    && let Ok(subst) =
                        CompleteSubst::for_owner(self.db, use_.impl_().into(), impl_args)
                {
                    let bounds = crate::analysis::ty::const_ty::const_body_assumptions(
                        self.db,
                        const_body.scope(),
                    )
                    .extend_all_bounds(self.db);
                    for &bound in bounds.list(self.db) {
                        if let Ok(goal) = substitute_complete(self.db, bound, &subst) {
                            self.goal_in(cx, goal, |db| prove_outcome(db, cx, goal));
                        }
                    }
                }
            }
        }
    }
    impl<'db> TyVisitor<'db> for Reads<'db, '_> {
        fn db(&self) -> &'db dyn HirAnalysisDb {
            self.db
        }
        fn visit_const_ty(&mut self, value: &ConstTyId<'db>) {
            if self.found.is_some() || !self.seen.insert(*value) {
                return;
            }
            match value.data(self.db) {
                ConstTyData::UnEvaluated {
                    body,
                    ty,
                    template_ty,
                    capture,
                    ..
                } => {
                    if let Some(expected) = template_ty.or(*ty) {
                        self.body(*body, expected, capture);
                    }
                }
                ConstTyData::Abstract(expr, _) => {
                    if let crate::analysis::ty::const_expr::ConstExpr::TraitConst(use_) =
                        expr.data(self.db)
                    {
                        let goal = use_.inst();
                        let cx = self.cx;
                        self.goal_in(cx, goal, |db| prove_outcome(db, cx, goal));
                    }
                }
                _ => {}
            }
            walk_const_ty(self, value);
        }
    }
    let mut reads = Reads {
        db,
        cx,
        found: None,
        seen: FxHashSet::default(),
        demands,
    };
    ty.visit_with(&mut reads);
    reads.found
}

/// What a written type reads of a module's frame: a chosen implementation its
/// constants ask for (`type_choice_read`), or a constant whose value reads one
/// (`frame_dependent_const`).
fn type_frame_read<'db>(
    db: &'db dyn HirAnalysisDb,
    ty: TyId<'db>,
    cx: TraitSolveCx<'db>,
    demands: &mut GenerationDemands,
) -> Option<TraitInstId<'db>> {
    type_choice_read(db, ty, cx, demands).or_else(|| frame_dependent_const(db, ty, false))
}

/// The goal of a chosen implementation that a constant in `ty` reads from a
/// module's frame, if any. A named constant is one value, fixed under its own
/// module's frame (`const_frame_read`), so a type that uses it reads that
/// frame wherever the type is written. An anonymous constant written in a
/// framed module's declaration is checked under the frame (`declaration`; a
/// body reads its own choices at each position), and a constant it uses is
/// read as a named one is. A function it calls is not followed: it runs under
/// its own module's frame, and its value is the one it is given.
fn frame_dependent_const<'db>(
    db: &'db dyn HirAnalysisDb,
    ty: TyId<'db>,
    declaration: bool,
) -> Option<TraitInstId<'db>> {
    use crate::analysis::ty::{
        const_ty::{ConstTyData, ConstTyId},
        visitor::{TyVisitable, TyVisitor, walk_const_ty},
    };
    struct Reads<'db> {
        db: &'db dyn HirAnalysisDb,
        declaration: bool,
        found: Option<TraitInstId<'db>>,
        seen: FxHashSet<ConstTyId<'db>>,
    }
    impl<'db> TyVisitor<'db> for Reads<'db> {
        fn db(&self) -> &'db dyn HirAnalysisDb {
            self.db
        }
        fn visit_const_ty(&mut self, value: &ConstTyId<'db>) {
            if self.found.is_some() || !self.seen.insert(*value) {
                return;
            }
            let db = self.db;
            if let ConstTyData::UnEvaluated {
                body, const_def, ..
            } = value.data(db)
            {
                let framed = if self.declaration && const_def.is_none() {
                    module_with::scope_choices(db, body.scope())
                } else {
                    None
                };
                let written = framed.and_then(|frame| {
                    let cx =
                        TraitSolveCx::new(db, body.scope(), Tier::All).with_choices(Some(frame));
                    type_choice_read(
                        db,
                        TyId::const_ty(db, *value),
                        cx,
                        &mut GenerationDemands::default(),
                    )
                });
                self.found = written.or_else(|| const_frame_read(db, *value));
            }
            walk_const_ty(self, value);
        }
    }
    let mut reads = Reads {
        db,
        declaration,
        found: None,
        seen: FxHashSet::default(),
    };
    ty.visit_with(&mut reads);
    reads.found
}

/// The goal of a chosen implementation that the value of the constant `value`
/// reads from its own module's frame, directly or through the constants it
/// uses. The typed body of a constant of a framed module carries the frame, so
/// its own reads are those of `type_choice_read`; the constants it uses are
/// followed as `const_body_resolution_reenters` follows them. It reads typed
/// bodies, so it is a check of a written type and never a part of lowering or
/// of a module's frame. A cycle of constants reads nothing.
#[salsa::tracked(returns(copy), cycle_result = const_frame_read_cycle)]
fn const_frame_read<'db>(
    db: &'db dyn HirAnalysisDb,
    value: crate::analysis::ty::const_ty::ConstTyId<'db>,
) -> Option<TraitInstId<'db>> {
    use crate::analysis::ty::const_ty::{
        ConstTyData, ConstTyId, const_ty_from_assoc_const_use, const_ty_from_inherent_const_use,
    };
    let data = value.data(db);
    let ConstTyData::UnEvaluated {
        body,
        ty,
        template_ty,
        capture,
        ..
    } = data
    else {
        return None;
    };
    let owner = data.unevaluated_owner(template_ty.or(*ty)?)?;
    if module_with::body_frame(db, owner).is_some() {
        let cx = TraitSolveCx::new(db, body.scope(), Tier::All);
        let own = type_choice_read(
            db,
            TyId::const_ty(db, value),
            cx,
            &mut GenerationDemands::default(),
        );
        if own.is_some() {
            return own;
        }
    }
    infer_body(db, owner).1.const_refs().find_map(|reference| {
        let used = match reference {
            ConstRef::Const(used) => {
                ConstTyId::from_body(db, used.body(db).to_opt()?, Some(used.ty(db)), Some(used))
            }
            ConstRef::TraitConst { use_, .. } => const_ty_from_assoc_const_use(
                db,
                use_.with_inst(capture.specialize(db, use_.inst())),
            )?,
            ConstRef::InherentConst { use_, .. } => const_ty_from_inherent_const_use(db, use_)?,
        };
        const_frame_read(db, used)
    })
}

fn const_frame_read_cycle<'db>(
    _db: &'db dyn HirAnalysisDb,
    _: salsa::Id,
    _: crate::analysis::ty::const_ty::ConstTyId<'db>,
) -> Option<TraitInstId<'db>> {
    None
}
