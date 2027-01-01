//! Const declaration requirements are discharged after inference, for every body
//! owner. Concrete discharge uses ordinary CTFE. A use whose arguments mention
//! the caller's parameters is evaluated under the caller's assumptions first;
//! when that is blocked on the parameters, symbolic forwarding compares
//! resolved, typed expressions after substitution, without evaluating
//! unknown parameters or assuming the obligation being checked.
use super::*;
use crate::analysis::name_resolution::{
    TypePosition,
    method_selection::{MethodCandidate, select_method_candidate},
    resolve_path_with_minter, resolve_valid_trait_path,
};
use crate::analysis::ty::canonical::Canonicalized;
use crate::analysis::ty::family_fault::{first_non_plain_const_param, refused_family_params};
use crate::analysis::ty::trait_resolution::{
    PendingReason, check_written_type_wf, constraint::collect_constraints,
};
use crate::analysis::ty::{
    const_ty::{ConstBodyLowering, ConstTyData, LoweringContext},
    subst::substitute_complete,
    ty_def::TyFlags,
    ty_error::{check_written_ty, diag_from_invalid_cause, has_non_visibility_written_ty_error},
    ty_lower::{
        CompleteSubst, SubstError, lower_hir_ty_with_resolutions, lower_opt_const_body,
        lower_type_alias,
    },
};
use crate::hir_def::{
    CompBinOp, GenericArg, GenericArgListId, ItemKind, UnOp, scope_graph::ScopeId,
};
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

/// Only primitive size equalities on resolved paths can compose. In
/// particular, a user-defined equality need not be transitive.
#[derive(Clone, Copy, PartialEq, Eq, Hash)]
enum SizePath<'db> {
    Param(TyId<'db>),
    Associated(TraitInstId<'db>, crate::hir_def::IdentId<'db>),
}

impl<'db> PredicateKey<'db> {
    fn size_path(&self, db: &'db dyn HirAnalysisDb) -> Option<SizePath<'db>> {
        if self.ty != TyId::usize(db) || self.operation.is_some() || self.builtin.is_some() {
            return None;
        }
        match self.term {
            PredicateTerm::TypeConst(ty) => {
                let TyData::ConstTy(id) = ty.data(db) else {
                    return None;
                };
                matches!(id.data(db), ConstTyData::TyParam(..)).then_some(SizePath::Param(ty))
            }
            PredicateTerm::TraitConst(inst, name) => Some(SizePath::Associated(inst, name)),
            _ => None,
        }
    }

    fn size_equality(&self, db: &'db dyn HirAnalysisDb) -> Option<(SizePath<'db>, SizePath<'db>)> {
        let PredicateTerm::Binary(BinOp::Comp(CompBinOp::Eq), left, right) = &self.term else {
            return None;
        };
        if self.operation.is_some()
            || self.builtin != Some(BuiltinOp::Binary(BinaryOp::Comp(CompBinOp::Eq)))
        {
            return None;
        }
        Some((left.size_path(db)?, right.size_path(db)?))
    }
}

/// Search only the caller's established equalities. A const parameter
/// already denotes a value. An associated constant can fail to evaluate,
/// so even a reflexive goal on that path needs evidence.
fn sizes_connected<'db>(
    edges: &FxHashMap<SizePath<'db>, Vec<SizePath<'db>>>,
    start: SizePath<'db>,
    end: SizePath<'db>,
) -> bool {
    if start == end && matches!(start, SizePath::Param(_)) {
        return true;
    }
    let mut pending = vec![start];
    let mut seen = FxHashSet::default();
    while let Some(path) = pending.pop() {
        if seen.insert(path)
            && let Some(neighbors) = edges.get(&path)
        {
            if neighbors.contains(&end) {
                return true;
            }
            pending.extend(neighbors.iter().copied());
        }
    }
    false
}

/// Computes the `#2180` size-equality representative map for `caller`, mapping
/// each `usize` const parameter to the lowest-index parameter in its equivalence
/// class.
#[salsa::tracked(returns(ref), cycle_initial = size_equality_representatives_cycle_initial)]
fn size_equality_representatives<'db>(
    db: &'db dyn HirAnalysisDb,
    caller: GenericParamOwner<'db>,
) -> FxHashMap<ConstTyId<'db>, ConstTyId<'db>> {
    let Ok(premises) = caller_premises(db, caller) else {
        return FxHashMap::default();
    };
    let mut edges = FxHashMap::<SizePath<'db>, Vec<SizePath<'db>>>::default();
    for (premise, premise_subst) in premises {
        let Some(premise_typed) = check_predicate_formation(db, premise).well_formed() else {
            continue;
        };
        let Ok(Some(premise_key)) = predicate_key(db, premise, premise_typed, &premise_subst)
        else {
            continue;
        };
        if let Some((a, b)) = premise_key.size_equality(db) {
            edges.entry(a).or_default().push(b);
            edges.entry(b).or_default().push(a);
        }
    }
    if edges.is_empty() {
        return FxHashMap::default();
    }
    let mut reps = FxHashMap::default();
    let mut visited = FxHashSet::default();
    for &start in edges.keys() {
        if !visited.insert(start) {
            continue;
        }
        let mut pending = vec![start];
        let mut component_params: Vec<(usize, ConstTyId<'db>)> = Vec::new();
        while let Some(path) = pending.pop() {
            if let SizePath::Param(ty) = path
                && let TyData::ConstTy(cid) = ty.data(db)
                && let ConstTyData::TyParam(p, _) = cid.data(db)
            {
                component_params.push((p.idx, *cid));
            }
            if let Some(neighbors) = edges.get(&path) {
                for &next in neighbors {
                    if visited.insert(next) {
                        pending.push(next);
                    }
                }
            }
        }
        if let Some(&(_, best)) = component_params.iter().min_by_key(|(idx, _)| *idx) {
            for &(_, cid) in &component_params {
                if cid != best {
                    reps.insert(cid, best);
                }
            }
        }
    }
    reps
}

fn size_equality_representatives_cycle_initial<'db>(
    _: &'db dyn HirAnalysisDb,
    _: salsa::Id,
    _: GenericParamOwner<'db>,
) -> FxHashMap<ConstTyId<'db>, ConstTyId<'db>> {
    FxHashMap::default()
}

/// Canonicalizes a `usize` const-parameter path to the lowest-index parameter
/// in its `#2180` `where` size-equality equivalence class for `scope`.
pub(crate) fn canonical_size_equality_const<'db>(
    db: &'db dyn HirAnalysisDb,
    scope: ScopeId<'db>,
    const_ty: ConstTyId<'db>,
) -> ConstTyId<'db> {
    let ConstTyData::TyParam(param, _) = const_ty.data(db) else {
        return const_ty;
    };
    // Keep external item headers/signatures in their declared parameter names
    // so callers can infer each const parameter independently before checking
    // the callee's `where` equalities. Bodies and module-level trait-solver
    // scopes apply the representative quotient.
    if matches!(
        scope,
        ScopeId::Item(
            ItemKind::Func(_)
                | ItemKind::Impl(_)
                | ItemKind::ImplTrait(_)
                | ItemKind::Struct(_)
                | ItemKind::Enum(_)
                | ItemKind::TypeAlias(_)
        )
    ) {
        return const_ty;
    }
    let caller = match premise_owner_in_scope(db, scope) {
        Some(caller) => caller,
        // `table_solver` normalizes goals under a module scope rather than the
        // body scope; only fall back to the parameter's owner from module
        // scopes (never from `where`-clause predicate bodies where
        // `premise_owner_in_scope` intentionally refused to avoid cycles).
        None if matches!(scope.item(), ItemKind::Mod(_) | ItemKind::TopMod(_)) => {
            let Some(caller) = premise_owner_in_scope(db, param.owner) else {
                return const_ty;
            };
            caller
        }
        None => return const_ty,
    };
    size_equality_representatives(db, caller)
        .get(&const_ty)
        .copied()
        .unwrap_or(const_ty)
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
                        Some(ConstRef::InherentConst(reference)) => PredicateTerm::InherentConst(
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
pub enum RequirementFailure<'db> {
    /// The condition evaluated to `false`.
    False,
    /// The requirement depends on itself.
    Recursive,
    /// Compile-time evaluation of the condition stopped.
    Evaluation(EvaluationStop<'db>),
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
pub enum EvaluationStop<'db> {
    DivisionByZero,
    Overflow,
    StepLimit,
    RecursionLimit,
    RecursiveConst,
    /// Evaluation reached a body that fails its semantic analysis.
    BodyCheck(SemanticDiagnosticId<'db>),
}

impl<'db> RequirementFailure<'db> {
    fn from_evaluation(cause: &InvalidCause<'db>) -> Self {
        Self::Evaluation(match cause {
            InvalidCause::ConstEvalDivisionByZero { .. } => EvaluationStop::DivisionByZero,
            InvalidCause::ConstEvalArithmeticOverflow { .. } => EvaluationStop::Overflow,
            InvalidCause::ConstEvalStepLimitExceeded { .. } => EvaluationStop::StepLimit,
            InvalidCause::ConstEvalRecursionLimitExceeded { .. } => EvaluationStop::RecursionLimit,
            InvalidCause::ConstEvalRecursiveConst { .. } => EvaluationStop::RecursiveConst,
            InvalidCause::ConstEvalBodyCheck { diagnostic, .. } => {
                EvaluationStop::BodyCheck(*diagnostic)
            }
            _ => return Self::NotEstablished,
        })
    }
}

/// Whether a use's const requirement holds.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash, SalsaValue)]
pub(super) enum Discharge<'db> {
    Holds,
    Pending(PendingReason),
    Fails(RequirementFailure<'db>),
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
}

impl<'db> RequirementCheck<'db> {
    fn unmet(
        &mut self,
        primary: DynLazySpan<'db>,
        predicate: Body<'db>,
        failure: RequirementFailure<'db>,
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
    }
}

fn unmet_requirement_diag<'db>(
    primary: DynLazySpan<'db>,
    predicate: Body<'db>,
    failure: RequirementFailure<'db>,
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
        return PredicateFormation {
            diags: infer_body(db, owner).0.clone(),
            status: FormationStatus::IllFormed,
        };
    }
    // The condition is checked as every body is (`checked_body`).
    let CheckedBody {
        mut diags,
        typed,
        recursive,
    } = checked_body(db, owner);
    // A recursive failure is absorbing, and is reported once, at this predicate.
    let status = if recursive {
        diags = vec![BodyDiag::RecursiveConstRequirement(body.span().into()).into()];
        FormationStatus::Recursive
    } else if diags_allow_evaluation(db, &diags) {
        FormationStatus::WellFormed(typed)
    } else {
        FormationStatus::IllFormed
    };
    PredicateFormation { diags, status }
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
        GenericParamOwner::TypeAlias(alias) => Some(
            lower_type_alias(db, alias)
                .alias_to(db)
                .instantiate_identity(),
        ),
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

/// The conditions of each fully applied record or enum in `ty`, instantiated
/// with its arguments.
fn type_conditions<'db>(
    db: &'db dyn HirAnalysisDb,
    ty: TyId<'db>,
    conditions: &mut Vec<(Body<'db>, CompleteSubst<'db>)>,
) -> Result<(), SubstError<'db>> {
    let (_, args) = ty.decompose_ty_app(db);
    for &arg in args {
        type_conditions(db, arg, conditions)?;
    }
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
}

/// A condition of a record or enum in `ty`, if any.
fn first_condition<'db>(db: &'db dyn HirAnalysisDb, ty: TyId<'db>) -> Option<Body<'db>> {
    ty.decompose_ty_app(db)
        .1
        .iter()
        .find_map(|&arg| first_condition(db, arg))
        .or_else(|| {
            adt_declaration(db, ty)?
                .where_clause(db)
                .const_predicates(db)
                .first()
                .copied()
        })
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
    }
    let mut check = checker.check_inferred_types(&entered);
    for (nested, expected) in expression_const_bodies(db, owner, body, typed) {
        check.extend(anon_const_position_check(db, nested, expected));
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
        Self {
            db,
            scope: owner.scope(),
            typed,
            body,
            premise_owner: requirement_premise_owner(db, owner),
            direct_callees,
            written: written_applications(db, owner),
            entered: FxHashSet::default(),
            check: RequirementCheck::default(),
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
            if let Some(unmet) =
                check_path_application(self.db, *application, self.scope, &self.written)
            {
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
            && let Some(unmet) = check_type_requirements(self.db, ty, self.scope, &self.written)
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
            if let Discharge::Fails(failure) = discharge_requirement(
                db,
                WhereClauseOwner::Func(func),
                predicate,
                args.to_vec(),
                premise_owner,
            ) {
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
                while let Some(unmet) = check_type_requirements(db, ty, scope, &reported) {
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
    let owner = BodyOwner::AnonConstBody { body, expected };
    let (diags, typed) = infer_body(db, owner);
    if diags_allow_evaluation(db, diags) {
        // Evaluation defaults an integer literal's open type, but a copied
        // mutable access is an error all the same.
        let mut check = check_body_requirements(db, owner, typed);
        check.diags.extend(
            diags
                .iter()
                .filter(|diag| matches!(diag, FuncBodyDiag::Body(BodyDiag::MutAccessCopied { .. })))
                .cloned(),
        );
        return check;
    }
    // The type reports a failure only if the constant lowers to an invalid
    // one whose error renders, never one of name resolution, of a path's
    // segments or of its generic arguments; the parser reports a parse error.
    // A constant that lowers to a valid, evaluated one although its body
    // failed was read without inference: a lone path as what it names, an
    // integer expression evaluated directly, either retyped to `expected`,
    // and the type checks what it read. Then the body's other diagnostics
    // are the type's or false. A qualified path that names no constant is
    // left unevaluated for its uses to check, and nothing has validated the
    // body: then they are all the position's.
    let position = body.scope().parent(db).unwrap_or(body.scope());
    let lowered = lower_opt_const_body(
        db,
        Partial::Present(body),
        position,
        typed.assumptions(),
        &LoweringContext::new(),
    )
    .evaluate(db, Some(expected));
    let const_mismatch = lowered
        .ty(db)
        .invalid_cause(db)
        .and_then(|cause| match cause {
            InvalidCause::ConstTyMismatch { expected, given } => Some((expected, given)),
            _ => None,
        });
    let owns_all = matches!(lowered.data(db), ConstTyData::UnEvaluated { .. })
        || lowered.ty(db).invalid_cause(db).is_some_and(|cause| {
            !matches!(cause, InvalidCause::ParseError)
                && diag_from_invalid_cause(DynLazySpan::invalid(), &cause).is_none()
        });
    let mut skipped_const_mismatch = false;
    let diags = diags
        .iter()
        .filter(|diag| {
            if owns_all {
                return true;
            }
            if let Some((m_exp, m_giv)) = const_mismatch {
                if !skipped_const_mismatch
                    && matches!(
                        diag,
                        FuncBodyDiag::Body(BodyDiag::TypeMismatch { expected: e, given: g, .. })
                            if *e == m_exp && *g == m_giv
                    )
                {
                    skipped_const_mismatch = true;
                    return false;
                }
                return true;
            }
            matches!(
                diag,
                FuncBodyDiag::NameRes(_) | FuncBodyDiag::Ty(TyDiagCollection::PathRes(_))
            ) || matches!(
                diag,
                FuncBodyDiag::Body(BodyDiag::TypeMismatch { expected: e, .. }) if *e != expected
            )
        })
        .cloned()
        .collect();
    RequirementCheck {
        diags,
        ..RequirementCheck::default()
    }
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
    /// Types formed along the path whose obligations the result can discard.
    pub(crate) formed_types: Vec<TyId<'db>>,
}

impl<'db> PathRequirements<'db> {
    /// Adds what the resolution of one segment requires. This reads only
    /// declarations, so inference can call it while it resolves.
    pub(crate) fn add(
        &mut self,
        db: &'db dyn HirAnalysisDb,
        path: PathId<'db>,
        res: &PathRes<'db>,
        is_receiver: impl FnOnce() -> bool,
    ) {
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
        res.add_formed_types(
            db,
            path,
            |ty| {
                ty.flags(db)
                    .intersects(TyFlags::HAS_FAMILY | TyFlags::HAS_PROJECTION | TyFlags::HAS_VAR)
            },
            is_receiver,
            &mut self.formed_types,
        );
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
) -> Option<TypeRequirementFailure<'db>> {
    let declaration = adt_declaration(db, ty)?;
    let arity = collect_generic_params(db, declaration.into())
        .params(db)
        .len();
    if ty.decompose_ty_app(db).1.len() != arity {
        return None;
    }
    check_type_requirements(db, ty, scope, reported)
}

/// The anonymous constants a body writes in expression and pattern
/// positions, with the type each position checks it against: array repeat
/// lengths, explicit const arguments of calls, method calls and function
/// values, and const arguments of the other path segments. Types written in
/// the body are covered by `check_declared_type_requirements`.
fn expression_const_bodies<'db>(
    db: &'db dyn HirAnalysisDb,
    owner: BodyOwner<'db>,
    body: Body<'db>,
    typed: &TypedBody<'db>,
) -> Vec<(Body<'db>, TyId<'db>)> {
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
                let lowering_cx = LoweringContext::deferred();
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
                let mut receiver_ty = typed.expr_ty(db, *receiver);
                if receiver_ty.contains_type_eval(db) {
                    receiver_ty = crate::analysis::ty::normalize::normalize_ty(
                        db,
                        receiver_ty,
                        body.scope(),
                        typed.assumptions(),
                    );
                }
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

    let mut found: Vec<(Body<'db>, TyId<'db>)> = Vec::new();
    for (expr, data) in body.exprs(db).iter() {
        if typed.type_construct_lowering(expr).is_some() {
            continue;
        }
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
        found.extend(entries);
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
                found.extend(segment_args(lookup.path, scope, false));
            }
            continue;
        }
        if let Some(
            Pat::Path(Partial::Present(path), _)
            | Pat::PathTuple(Partial::Present(path), _)
            | Pat::Record(Partial::Present(path), _),
        ) = pat.borrowed().to_opt()
        {
            found.extend(segment_args(*path, body.scope(), true));
        }
    }
    // A body appears in one position, but two lookups can both find it.
    let mut seen = FxHashSet::default();
    found.retain(|(body, _)| seen.insert(*body));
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
        ConstRef::InherentConst(reference) => Some(vec![reference.receiver_ty()]),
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
    headers
        .into_iter()
        .filter(|&header| !carried.iter().any(|&ty| ty_mentions(db, ty, header)))
        .find_map(|header| check_type_requirements(db, header, scope, written))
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
    failure: RequirementFailure<'db>,
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub(crate) enum ConstructedAliasInstantiation<'db> {
    Ready {
        ty: TyId<'db>,
        forms: Vec<TyId<'db>>,
        pending: Option<PendingReason>,
    },
    Invalid,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(crate) enum ConstructedTypeValidity {
    Valid,
    Pending(PendingReason),
    Invalid,
}

enum TypeRequirementStatus<'db> {
    Satisfied,
    Pending(PendingReason),
    Unmet(TypeRequirementFailure<'db>),
}

pub(crate) fn check_formed_alias_apps_validity<'db>(
    db: &'db dyn HirAnalysisDb,
    alias_apps: &[crate::analysis::ty::ty_lower::FormedAliasApp<'db>],
    enclosing: Option<&crate::analysis::ty::ty_lower::CompleteSubst<'db>>,
    cx: TraitSolveCx<'db>,
) -> ConstructedTypeValidity {
    let mut pending = None;
    for app in alias_apps {
        let mut app_bounds = collect_constraints(db, app.alias.into()).instantiate_identity();
        if let Some(enclosing) = enclosing {
            let Ok(specialized) = substitute_complete(db, app_bounds, enclosing) else {
                return ConstructedTypeValidity::Invalid;
            };
            app_bounds = specialized;
        }
        let Ok(app_subst) = CompleteSubst::for_owner(db, app.alias.into(), app.args.clone()) else {
            return ConstructedTypeValidity::Invalid;
        };
        let Ok(app_bounds) = substitute_complete(db, app_bounds, &app_subst) else {
            return ConstructedTypeValidity::Invalid;
        };
        match check_goals_wf(db, cx, app_bounds.list(db)) {
            WellFormedness::WellFormed => {}
            WellFormedness::Pending(reason) => reason.record(&mut pending),
            WellFormedness::IllFormed { .. } | WellFormedness::UnformableGoal(_) => {
                return ConstructedTypeValidity::Invalid;
            }
        }
    }
    match pending {
        Some(reason) => ConstructedTypeValidity::Pending(reason),
        None => ConstructedTypeValidity::Valid,
    }
}

pub(crate) fn instantiate_constructed_alias<'db>(
    db: &'db dyn HirAnalysisDb,
    alias: &crate::analysis::ty::ty_lower::TyAlias<'db>,
    enclosing: Option<&crate::analysis::ty::ty_lower::CompleteSubst<'db>>,
    args: &[TyId<'db>],
    scope: ScopeId<'db>,
    premise_scope: ScopeId<'db>,
    assumptions: PredicateListId<'db>,
) -> ConstructedAliasInstantiation<'db> {
    let Some((ty, forms, alias_apps, bounds, args)) = (|| {
        if args.len() > alias.param_set.explicit_param_count(db) {
            return None;
        }
        use crate::analysis::ty::generic_defaults::DefaultApplication;

        let owner = alias.alias.into();
        let mut ty = alias.alias_to(db).instantiate_identity();
        let mut forms = alias.formed_types(db).to_vec();
        let mut alias_apps = alias.formed_alias_apps(db).to_vec();
        let mut bounds = collect_constraints(db, owner).instantiate_identity();
        // Like the RHS, erased default operands must see the enclosing
        // substitution before the alias arguments are inserted.
        use crate::analysis::ty::generic_defaults::{GenericDefault, generic_default};
        for index in args.len()..alias.param_set.explicit_param_count(db) {
            if let Some(GenericDefault::Type {
                formed_types,
                formed_alias_apps,
                ..
            }) = generic_default(db, owner, index).as_ref().ok()?
            {
                forms.extend(formed_types.clone().instantiate_identity());
                alias_apps.extend(formed_alias_apps.clone().instantiate_identity());
            }
        }
        let lowering = LoweringContext::new();
        let application = if let Some(enclosing) = enclosing {
            // These templates still contain the alias's own parameters. The
            // enclosing substitution must never see the caller's operands.
            ty = substitute_complete(db, ty, enclosing).ok()?;
            forms = substitute_complete(db, forms, enclosing).ok()?;
            alias_apps = substitute_complete(db, alias_apps, enclosing).ok()?;
            bounds = substitute_complete(db, bounds, enclosing).ok()?;
            DefaultApplication::ConstructedAlias(enclosing)
        } else {
            DefaultApplication::StructuralMetadata(&lowering)
        };
        let args = alias
            .param_set
            .complete_args(db, &[], args, application)
            .ok()?;
        let subst = CompleteSubst::for_owner(db, owner, args).ok()?;
        let ty = substitute_complete(db, ty, &subst).ok()?;
        let forms = substitute_complete(db, forms, &subst).ok()?;
        let alias_apps = substitute_complete(db, alias_apps, &subst).ok()?;
        let bounds = substitute_complete(db, bounds, &subst).ok()?;
        Some((ty, forms, alias_apps, bounds, subst.values().to_vec()))
    })() else {
        return ConstructedAliasInstantiation::Invalid;
    };
    let cx = TraitSolveCx::new(db, scope).with_assumptions(assumptions);
    let mut pending = None;
    match check_goals_wf(db, cx, bounds.list(db)) {
        WellFormedness::WellFormed => {}
        WellFormedness::Pending(reason) => reason.record(&mut pending),
        WellFormedness::IllFormed { .. } | WellFormedness::UnformableGoal(_) => {
            return ConstructedAliasInstantiation::Invalid;
        }
    }
    match check_formed_alias_apps_validity(db, &alias_apps, enclosing, cx) {
        ConstructedTypeValidity::Valid => {}
        ConstructedTypeValidity::Pending(reason) => reason.record(&mut pending),
        ConstructedTypeValidity::Invalid => return ConstructedAliasInstantiation::Invalid,
    }
    // A computed default can itself fault even if the RHS erases it
    // and none of its nested forms have requirements.
    for arg in args {
        use crate::analysis::ty::ty_error::{demanded_ground_const_cause, first_invalid_ty_cause};
        let arg = normalize_ty(db, arg, scope, assumptions);
        if let Some(cause) = first_invalid_ty_cause(db, arg) {
            match cause {
                InvalidCause::PendingDependency(reason, _) => reason.record(&mut pending),
                _ => return ConstructedAliasInstantiation::Invalid,
            }
        }
        if let Some(cause) = demanded_ground_const_cause(db, arg) {
            match cause {
                InvalidCause::PendingDependency(reason, _) => reason.record(&mut pending),
                _ => return ConstructedAliasInstantiation::Invalid,
            }
        }
        match constructed_type_validity(db, arg, scope, premise_scope, assumptions) {
            ConstructedTypeValidity::Valid => {}
            ConstructedTypeValidity::Pending(reason) => reason.record(&mut pending),
            ConstructedTypeValidity::Invalid => return ConstructedAliasInstantiation::Invalid,
        }
    }
    ConstructedAliasInstantiation::Ready { ty, forms, pending }
}

pub(crate) fn constructed_type_validity<'db>(
    db: &'db dyn HirAnalysisDb,
    ty: TyId<'db>,
    scope: ScopeId<'db>,
    premise_scope: ScopeId<'db>,
    assumptions: PredicateListId<'db>,
) -> ConstructedTypeValidity {
    let mut pending = None;
    let solve_cx = TraitSolveCx::new(db, scope).with_assumptions(assumptions);
    match check_ty_wf(db, solve_cx, ty) {
        WellFormedness::WellFormed => {}
        WellFormedness::Pending(reason) => reason.record(&mut pending),
        WellFormedness::IllFormed { .. } | WellFormedness::UnformableGoal(_) => {
            return ConstructedTypeValidity::Invalid;
        }
    }
    match check_type_requirements_status(db, ty, premise_scope, &FxHashSet::default(), true) {
        TypeRequirementStatus::Satisfied => {}
        TypeRequirementStatus::Pending(reason) => reason.record(&mut pending),
        TypeRequirementStatus::Unmet(_) => return ConstructedTypeValidity::Invalid,
    }
    pending.map_or(
        ConstructedTypeValidity::Valid,
        ConstructedTypeValidity::Pending,
    )
}

/// Returns the first unmet requirement in `ty`. Failures of the
/// applications in `reported` were already reported where those types
/// entered, so the search continues past them.
fn check_type_requirements<'db>(
    db: &'db dyn HirAnalysisDb,
    ty: TyId<'db>,
    scope: ScopeId<'db>,
    reported: &FxHashSet<TyId<'db>>,
) -> Option<TypeRequirementFailure<'db>> {
    match check_type_requirements_status(db, ty, scope, reported, false) {
        TypeRequirementStatus::Unmet(failure) => Some(failure),
        TypeRequirementStatus::Satisfied | TypeRequirementStatus::Pending(_) => None,
    }
}

fn check_type_requirements_status<'db>(
    db: &'db dyn HirAnalysisDb,
    ty: TyId<'db>,
    scope: ScopeId<'db>,
    reported: &FxHashSet<TyId<'db>>,
    include_ground: bool,
) -> TypeRequirementStatus<'db> {
    check_type_requirements_inner(
        db,
        ty,
        scope,
        reported,
        include_ground,
        &mut FxHashSet::default(),
    )
}

fn check_type_requirements_inner<'db>(
    db: &'db dyn HirAnalysisDb,
    ty: TyId<'db>,
    scope: ScopeId<'db>,
    reported: &FxHashSet<TyId<'db>>,
    include_ground: bool,
    seen: &mut FxHashSet<TyId<'db>>,
) -> TypeRequirementStatus<'db> {
    if !seen.insert(ty) {
        return TypeRequirementStatus::Satisfied;
    }
    let mut pending = None;
    let (base, args) = ty.decompose_ty_app(db);
    for &arg in args {
        match check_type_requirements_inner(db, arg, scope, reported, include_ground, seen) {
            TypeRequirementStatus::Satisfied => {}
            TypeRequirementStatus::Pending(reason) => reason.record(&mut pending),
            unmet @ TypeRequirementStatus::Unmet(_) => return unmet,
        }
    }
    if reported.contains(&ty) {
        return pending.map_or(
            TypeRequirementStatus::Satisfied,
            TypeRequirementStatus::Pending,
        );
    }
    let TyData::TyBase(TyBase::Adt(adt)) = base.data(db) else {
        return pending.map_or(
            TypeRequirementStatus::Satisfied,
            TypeRequirementStatus::Pending,
        );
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
        return pending.map_or(
            TypeRequirementStatus::Satisfied,
            TypeRequirementStatus::Pending,
        );
    }
    if args.len() != collect_generic_params(db, generic_owner).params(db).len() {
        return TypeRequirementStatus::Unmet(TypeRequirementFailure {
            ty,
            predicate: predicates[0],
            failure: partially_applied,
        });
    }
    let has_var = args.iter().any(|arg| arg.has_var(db));
    let caller = premise_owner_in_scope(db, scope);
    for &predicate in predicates {
        let outcome = if checked_at_uses(db, predicate) {
            if has_var {
                continue;
            }
            discharge_requirement(db, declaration, predicate, args.to_vec(), caller)
        } else if include_ground {
            discharge_ground_requirement(db, predicate)
        } else {
            continue;
        };
        match outcome {
            Discharge::Holds => {}
            Discharge::Pending(reason) => reason.record(&mut pending),
            Discharge::Fails(failure) => {
                return TypeRequirementStatus::Unmet(TypeRequirementFailure {
                    ty,
                    predicate,
                    failure,
                });
            }
        }
    }
    pending.map_or(
        TypeRequirementStatus::Satisfied,
        TypeRequirementStatus::Pending,
    )
}

fn discharge_ground_requirement<'db>(
    db: &'db dyn HirAnalysisDb,
    predicate: Body<'db>,
) -> Discharge<'db> {
    let typed = match &check_predicate_formation(db, predicate).status {
        FormationStatus::WellFormed(typed) => typed,
        FormationStatus::IllFormed => {
            return Discharge::Fails(RequirementFailure::NotEstablished);
        }
        FormationStatus::Recursive => return Discharge::Fails(RequirementFailure::Recursive),
    };
    let owner = BodyOwner::const_predicate(db, predicate);
    match condition_outcome(db, owner, GenericSubst::none(db)) {
        ConditionOutcome::True => Discharge::Holds,
        ConditionOutcome::False => Discharge::Fails(RequirementFailure::False),
        ConditionOutcome::NotBool | ConditionOutcome::Blocked(_) => {
            if typed.pending_dependency().is_some() {
                Discharge::Pending(PendingReason::Input)
            } else {
                Discharge::Fails(RequirementFailure::NotEstablished)
            }
        }
        ConditionOutcome::Failed(cause) => {
            if let InvalidCause::PendingDependency(reason, _) = cause {
                Discharge::Pending(reason)
            } else {
                Discharge::Fails(RequirementFailure::from_evaluation(&cause))
            }
        }
    }
}

#[salsa::tracked(returns(copy), cycle_initial=requirement_cycle_initial)]
fn discharge_requirement<'db>(
    db: &'db dyn HirAnalysisDb,
    declaration: WhereClauseOwner<'db>,
    predicate: Body<'db>,
    args: Vec<TyId<'db>>,
    caller: Option<GenericParamOwner<'db>>,
) -> Discharge<'db> {
    let typed = match &check_predicate_formation(db, predicate).status {
        FormationStatus::WellFormed(typed) => typed,
        FormationStatus::IllFormed => {
            return Discharge::Fails(RequirementFailure::NotEstablished);
        }
        FormationStatus::Recursive => return Discharge::Fails(RequirementFailure::Recursive),
    };
    if let Some(reason) = args
        .iter()
        .filter_map(|arg| crate::analysis::ty::visitor::pending_reason(db, *arg))
        .max()
    {
        return Discharge::Pending(reason);
    }
    let not_instantiable = Discharge::Fails(RequirementFailure::NotInstantiable);
    // The use's arguments name the caller's parameters as its body and
    // assumptions do; premises are stated over the caller's full parameter
    // list instead.
    let use_args = args.clone();
    let args = match caller {
        Some(caller) => match caller_args(db, caller, args) {
            Ok(args) => args,
            Err(_) => return not_instantiable,
        },
        None => args,
    };
    let Ok(subst) = requirement_subst(db, declaration, &args) else {
        return not_instantiable;
    };
    // The use leaves the predicate generic when an argument for one of the
    // parameters it mentions still mentions a parameter.
    let mut symbolic = false;
    for &param in predicate_params(db, predicate) {
        let Ok(arg) = substitute_complete(db, param, &subst) else {
            return not_instantiable;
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
            match condition_outcome_in(db, owner, subst, impl_env) {
                ConditionOutcome::True => return Discharge::Holds,
                ConditionOutcome::False => return Discharge::Fails(RequirementFailure::False),
                // A body that fails its analysis fails whatever the arguments.
                ConditionOutcome::Failed(cause @ InvalidCause::ConstEvalBodyCheck { .. }) => {
                    return Discharge::Fails(RequirementFailure::from_evaluation(&cause));
                }
                ConditionOutcome::Failed(InvalidCause::PendingDependency(reason, _)) => {
                    return Discharge::Pending(reason);
                }
                ConditionOutcome::NotBool
                | ConditionOutcome::Blocked(_)
                | ConditionOutcome::Failed(_) => {}
            }
        }
        let Ok(key) = predicate_key(db, predicate, typed, &subst) else {
            return if typed.pending_dependency().is_some() {
                Discharge::Pending(PendingReason::Input)
            } else {
                not_instantiable
            };
        };
        if let Some(key) = &key {
            let size_goal = key.size_equality(db);
            if let Some((a, b)) = size_goal
                && a == b
                && matches!(a, SizePath::Param(_))
            {
                return Discharge::Holds;
            }
            if let Some(caller) = caller {
                let Ok(premises) = caller_premises(db, caller) else {
                    return not_instantiable;
                };
                let mut edges = FxHashMap::<_, Vec<_>>::default();
                for (premise, premise_subst) in premises {
                    let Some(premise_typed) = check_predicate_formation(db, premise).well_formed()
                    else {
                        continue;
                    };
                    let Ok(premise_key) = predicate_key(db, premise, premise_typed, &premise_subst)
                    else {
                        return if premise_typed.pending_dependency().is_some() {
                            Discharge::Pending(PendingReason::Input)
                        } else {
                            not_instantiable
                        };
                    };
                    if premise_key.as_ref() == Some(key) {
                        return Discharge::Holds;
                    }
                    if size_goal.is_some()
                        && let Some((a, b)) = premise_key.and_then(|p| p.size_equality(db))
                    {
                        edges.entry(a).or_default().push(b);
                        edges.entry(b).or_default().push(a);
                    }
                }
                if let Some((a, b)) = size_goal
                    && sizes_connected(&edges, a, b)
                {
                    return Discharge::Holds;
                }
            }
        }
        if typed.pending_dependency().is_some() {
            return Discharge::Pending(PendingReason::Input);
        }
        return Discharge::Fails(if key.is_some() {
            RequirementFailure::NoMatchingPremise
        } else {
            RequirementFailure::NotForwardable
        });
    }
    let owner = BodyOwner::const_predicate(db, predicate);
    match condition_outcome(db, owner, GenericSubst::for_body_owner(db, owner, args)) {
        ConditionOutcome::True => Discharge::Holds,
        ConditionOutcome::False => Discharge::Fails(RequirementFailure::False),
        ConditionOutcome::NotBool | ConditionOutcome::Blocked(_) => {
            if typed.pending_dependency().is_some() {
                Discharge::Pending(PendingReason::Input)
            } else {
                Discharge::Fails(RequirementFailure::NotEstablished)
            }
        }
        ConditionOutcome::Failed(cause) => {
            if let InvalidCause::PendingDependency(reason, _) = cause {
                Discharge::Pending(reason)
            } else {
                Discharge::Fails(RequirementFailure::from_evaluation(&cause))
            }
        }
    }
}

// A requirement reached again while it is being discharged depends on itself.
fn requirement_cycle_initial<'db>(
    _db: &'db dyn HirAnalysisDb,
    _: salsa::Id,
    _declaration: WhereClauseOwner<'db>,
    _predicate: Body<'db>,
    _args: Vec<TyId<'db>>,
    _caller: Option<GenericParamOwner<'db>>,
) -> Discharge<'db> {
    Discharge::Fails(RequirementFailure::Recursive)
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
                    .valid_lowered(db)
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

/// A position in an item or body that the checks of what is written check:
/// `written_type_check` for requirements, and the bounds of written types
/// (`written_type_bounds`, and the body finalizer for a body's).
#[derive(Debug, Clone, PartialEq, Eq, SalsaValue)]
pub(super) enum WrittenEntry<'db> {
    /// Anonymous constants written in a type or trait reference, each with
    /// the type its position checks it against.
    ConstBodies(Vec<(Body<'db>, TyId<'db>)>),
    /// A written type, listed after the types nested in it.
    Type(WrittenType<'db>),
    /// A projection a qualified path names in a body's expression or
    /// pattern, as `<V<T> as Ty>::A` in `<V<T> as Ty>::A { x }`.
    Projection(WrittenProjection<'db>),
}

#[derive(Debug, Clone, PartialEq, Eq, SalsaValue)]
pub(super) struct WrittenType<'db> {
    pub(super) hir_ty: crate::hir_def::TypeId<'db>,
    pub(super) span: DynLazySpan<'db>,
    /// Its span as a type, unless it is written as a path, as a `with` key
    /// is.
    pub(super) ty_span: Option<crate::span::types::LazyTySpan<'db>>,
    pub(super) scope: ScopeId<'db>,
    /// The statement it is written in, in a body.
    pub(super) stmt: Option<StmtId>,
    /// The containing checker has no inferred expressions for this body.
    pub(super) in_untyped_const: bool,
    /// Its lowering, unless the listing lowers nothing (`written_type_sites`).
    lowered: Option<TyId<'db>>,
    /// How the path was positioned when written (`TypePosition::GenericArg`
    /// resolves ambiguous one-segment paths to constants before types).
    position: TypePosition,
    /// What the segments of its path require.
    requirements: PathRequirements<'db>,
    /// The index of the first entry nested in this type.
    pub(super) nested_from: usize,
}

impl<'db> WrittenType<'db> {
    fn valid_lowered(&self, db: &dyn HirAnalysisDb) -> Option<TyId<'db>> {
        self.lowered.filter(|ty| !ty.has_invalid(db))
    }

    pub(super) fn lower_in_position(
        &self,
        db: &'db dyn HirAnalysisDb,
        assumptions: PredicateListId<'db>,
    ) -> TyId<'db> {
        lower_hir_ty_with_requirements(db, self.hir_ty, self.scope, assumptions, self.position).0
    }
}

#[derive(Debug, Clone, PartialEq, Eq, SalsaValue)]
pub(super) struct WrittenProjection<'db> {
    pub(super) path: PathId<'db>,
    pub(super) scope: ScopeId<'db>,
    pub(super) span: DynLazySpan<'db>,
    /// The statement it is written in.
    pub(super) stmt: Option<StmtId>,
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
pub(super) fn written_types<'db>(
    db: &'db dyn HirAnalysisDb,
    item: ItemKind<'db>,
) -> &'db [WrittenEntry<'db>] {
    written_types_query(db, WrittenTypeRegion::new(db, item))
}

#[salsa::tracked]
fn written_types_query<'db>(
    db: &'db dyn HirAnalysisDb,
    region: WrittenTypeRegion<'db>,
) -> Vec<WrittenEntry<'db>> {
    collect_written(db, region.item(db), true)
}

/// Where `body` writes a type or names a projection, with nothing lowered
/// and no anonymous constants. Lowering a type takes the constraints of the
/// item the body is in (`assumptions_at`), which can need the body: a
/// constant in a function's bound is checked to lower the bound. The body's
/// check lists its types this way, and lowers them under its own
/// assumptions.
pub(super) fn written_type_sites<'db>(
    db: &'db dyn HirAnalysisDb,
    body: Body<'db>,
) -> &'db [WrittenEntry<'db>] {
    written_type_sites_query(db, WrittenTypeRegion::new(db, ItemKind::Body(body)))
}

#[salsa::tracked]
fn written_type_sites_query<'db>(
    db: &'db dyn HirAnalysisDb,
    region: WrittenTypeRegion<'db>,
) -> Vec<WrittenEntry<'db>> {
    collect_written(db, region.item(db), false)
}

fn collect_written<'db>(
    db: &'db dyn HirAnalysisDb,
    root: ItemKind<'db>,
    lower: bool,
) -> Vec<WrittenEntry<'db>> {
    use crate::hir_def::{TraitRefId, TypeKind};
    use crate::span::types::LazyTySpan;
    use crate::visitor::{
        Visitor, VisitorCtxt,
        prelude::{
            LazyBodySpan, LazyExprSpan, LazyGenericArgSpan, LazyItemSpan, LazyPathSpan,
            LazyStmtSpan, LazyTraitRefSpan,
        },
        walk_body, walk_expr, walk_generic_arg, walk_item, walk_path, walk_stmt, walk_trait_ref,
        walk_type,
    };
    struct Collector<'db> {
        db: &'db dyn HirAnalysisDb,
        root: ItemKind<'db>,
        /// Whether types are lowered and their anonymous constants listed.
        lower: bool,
        entries: Vec<WrittenEntry<'db>>,
        /// Type parameter defaults, and how deep the walk is inside one.
        /// `check_generic_default_bodies` owns the anonymous constants there,
        /// and finds them with the same rule (`written_type_const_args`).
        defaults: FxHashSet<crate::hir_def::TypeId<'db>>,
        default_depth: usize,
        /// The statement being walked, in a body.
        stmt: Option<StmtId>,
        in_untyped_const: bool,
        /// How deep the walk is inside a written type.
        type_depth: usize,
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
                && self.lower
                && self.default_depth == 0
            {
                let scope = ctxt.scope();
                let bodies =
                    trait_ref_const_args(self.db, path, scope, assumptions_at(self.db, scope));
                if !bodies.is_empty() {
                    self.entries.push(WrittenEntry::ConstBodies(bodies));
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
            let ty_span = ctxt.span();
            let span = ty_span.clone().map(Into::into);
            self.written_type(hir_ty, scope, span, ty_span, TypePosition::Type, |this| {
                this.walk_written_type(ctxt, hir_ty)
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
            let ty_span = span.into_type_arg().ty();
            let mut ty_ctxt = VisitorCtxt::new(self.db, scope, ty_span.clone());
            self.written_type(
                hir_ty,
                scope,
                Some(ty_span.clone().into()),
                Some(ty_span),
                TypePosition::GenericArg,
                |this| this.walk_written_type(&mut ty_ctxt, hir_ty),
            );
        }

        fn visit_stmt(
            &mut self,
            ctxt: &mut VisitorCtxt<'db, LazyStmtSpan<'db>>,
            stmt: StmtId,
            _: &Stmt<'db>,
        ) {
            let outer = self.stmt.replace(stmt);
            walk_stmt(self, ctxt, stmt);
            self.stmt = outer;
        }

        // A qualified path outside a written type names a projection.
        fn visit_path(
            &mut self,
            ctxt: &mut VisitorCtxt<'db, LazyPathSpan<'db>>,
            path: PathId<'db>,
        ) {
            let db = self.db;
            if self.type_depth == 0
                && let Some(span) = ctxt.span()
            {
                for segment in
                    std::iter::successors(Some(path), |path| path.parent(db)).filter(|segment| {
                        segment.parent(db).is_some_and(|parent| {
                            matches!(
                                parent.kind(db),
                                PathKind::QualifiedType { .. } | PathKind::Type(_)
                            )
                        })
                    })
                {
                    self.entries
                        .push(WrittenEntry::Projection(WrittenProjection {
                            path: segment,
                            scope: ctxt.scope(),
                            span: span.clone().into(),
                            stmt: self.stmt,
                        }));
                }
            }
            walk_path(self, ctxt, path);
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
                        None,
                        TypePosition::Type,
                        |this| walk_path(this, &mut key_ctxt, key),
                    );
                }
            }
            walk_expr(self, ctxt, expr);
        }
    }
    impl<'db> Collector<'db> {
        fn walk_written_type(
            &mut self,
            ctxt: &mut VisitorCtxt<'db, LazyTySpan<'db>>,
            hir_ty: crate::hir_def::TypeId<'db>,
        ) {
            let db = self.db;
            let scope = ctxt.scope();
            let Some((path, trait_)) = refused_family_path(
                db,
                hir_ty,
                scope,
                || assumptions_at(db, scope),
                &LoweringContext::new(),
            ) else {
                return walk_type(self, ctxt, hir_ty);
            };
            if let Some(parent) = path.parent(db)
                && self.lower
                && self.default_depth == 0
            {
                let bodies = trait_ref_const_args(db, parent, scope, assumptions_at(db, scope));
                if !bodies.is_empty() {
                    self.entries.push(WrittenEntry::ConstBodies(bodies));
                }
            }
            let params = (self.lower && self.default_depth == 0).then(|| {
                refused_family_params(
                    db,
                    trait_,
                    path,
                    scope,
                    assumptions_at(db, scope),
                    &LoweringContext::deferred(),
                )
            });
            walk_refused_family(self, ctxt, path, |this, ctxt, slot, body| {
                if let Some(expected) = params
                    .as_ref()
                    .and_then(|params| params.get(slot))
                    .and_then(Option::as_ref)
                    .and_then(|param| param.expected)
                {
                    this.entries
                        .push(WrittenEntry::ConstBodies(vec![(body, expected)]));
                    return;
                }
                let stmt = this.stmt.take();
                let outer = std::mem::replace(&mut this.in_untyped_const, true);
                walk_body(this, ctxt, body);
                this.in_untyped_const = outer;
                this.stmt = stmt;
            });
        }

        /// Lists a written type at `span`, written at `position`: the
        /// anonymous constants written in it, then the types nested in it,
        /// which `walk_nested` visits, then the type itself.
        fn written_type(
            &mut self,
            hir_ty: crate::hir_def::TypeId<'db>,
            scope: ScopeId<'db>,
            span: Option<DynLazySpan<'db>>,
            ty_span: Option<LazyTySpan<'db>>,
            position: TypePosition,
            walk_nested: impl FnOnce(&mut Self),
        ) {
            let db = self.db;
            let in_default = self.defaults.contains(&hir_ty);
            self.default_depth += usize::from(in_default);
            let (lowered, requirements) = if self.lower {
                let assumptions = assumptions_at(db, scope);
                if self.default_depth == 0 {
                    let bodies = written_const_args(db, hir_ty, scope, assumptions);
                    if !bodies.is_empty() {
                        self.entries.push(WrittenEntry::ConstBodies(bodies));
                    }
                }
                let (ty, requirements) =
                    lower_hir_ty_with_requirements(db, hir_ty, scope, assumptions, position);
                (Some(ty), requirements)
            } else {
                (None, PathRequirements::default())
            };
            let nested_from = self.entries.len();
            self.type_depth += 1;
            walk_nested(self);
            self.type_depth -= 1;
            if let Some(span) = span {
                self.entries.push(WrittenEntry::Type(WrittenType {
                    hir_ty,
                    span,
                    ty_span,
                    scope,
                    stmt: self.stmt,
                    in_untyped_const: self.in_untyped_const,
                    lowered,
                    position,
                    requirements,
                    nested_from,
                }));
            }
            self.default_depth -= usize::from(in_default);
        }
    }
    let mut collector = Collector {
        db,
        root,
        lower,
        entries: Vec::new(),
        defaults: FxHashSet::default(),
        default_depth: 0,
        stmt: None,
        in_untyped_const: false,
        type_depth: 0,
    };
    collector.visit_item(&mut VisitorCtxt::with_item(db, root), root);
    collector.entries
}

/// Lowers `hir_ty` in `position` and collects the path requirements its
/// resolution imposes.
///
/// What a path requires is read from the resolutions its lowering used for its
/// segments. A path of two or more segments passes through types that its
/// lowering does not hold. A one-segment path lowers to what it resolves to,
/// and its arguments are written types or anonymous constants of their own, so
/// it requires no more than the bounds of the alias it may name: its own last
/// resolution, the one its lowering kept. An alias's arguments are checked
/// after expansion or as constants (`written_const_args`).
fn lower_hir_ty_with_requirements<'db>(
    db: &'db dyn HirAnalysisDb,
    hir_ty: crate::hir_def::TypeId<'db>,
    scope: ScopeId<'db>,
    assumptions: PredicateListId<'db>,
    position: TypePosition,
) -> (TyId<'db>, PathRequirements<'db>) {
    use crate::hir_def::TypeKind;
    let (ty, resolutions, formed_types, path) = match hir_ty.data(db) {
        TypeKind::Path(Partial::Present(path)) => {
            let lowered = lower_hir_ty_with_resolutions(
                db,
                hir_ty,
                scope,
                assumptions,
                position,
                ConstBodyLowering::Eager,
            );
            let resolutions = lowered.resolutions;
            let resolutions = if path.len(db) > 1 {
                resolutions
            } else {
                let own = resolutions
                    .into_iter()
                    .rfind(|(resolved, _)| resolved == path);
                own.into_iter().collect()
            };
            (lowered.ty, resolutions, lowered.formed_types, Some(path))
        }
        _ => (
            match position {
                TypePosition::Type => lower_hir_ty(db, hir_ty, scope, assumptions),
                TypePosition::GenericArg => {
                    lower_hir_ty_with_resolutions(
                        db,
                        hir_ty,
                        scope,
                        assumptions,
                        TypePosition::GenericArg,
                        ConstBodyLowering::Eager,
                    )
                    .ty
                }
            },
            Vec::new(),
            Vec::new(),
            None,
        ),
    };
    let mut requirements = PathRequirements {
        formed_types,
        ..Default::default()
    };
    requirements.formed_types.retain(|ty| {
        ty.flags(db)
            .intersects(TyFlags::HAS_FAMILY | TyFlags::HAS_PROJECTION)
    });
    let mut prefixes = None;
    for (resolved, res) in &resolutions {
        requirements.add(db, *resolved, res, || {
            let prefixes = prefixes.get_or_insert_with(|| {
                std::iter::successors(path.and_then(|path| path.parent(db)), |path| {
                    path.parent(db)
                })
                .collect::<FxHashSet<_>>()
            });
            prefixes.contains(resolved)
        });
    }
    (ty, requirements)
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
    let solve_cx = |scope| {
        TraitSolveCx::new(db, scope).with_assumptions(param_env(db, enclosing_item(db, scope)))
    };
    let mut diags = Vec::new();
    // The failing application each entry reported, if any.
    let mut reported: Vec<Option<TyId<'db>>> = Vec::with_capacity(entries.len());
    for entry in entries {
        // A use of an alias meets the bounds of its parameters, as a use of a
        // struct does (`written_bound_failures`). Its requirements are checked
        // once they hold.
        let report = match entry {
            WrittenEntry::Projection(_) => None,
            WrittenEntry::ConstBodies(bodies) => {
                for &(body, expected) in bodies {
                    diags.extend(anon_const_position_check(db, body, expected).diags);
                }
                None
            }
            WrittenEntry::Type(written) => {
                let alias_bounds = &written.requirements.bounds;
                let has_unmet_bound = !alias_bounds.is_empty()
                    && check_goals_wf(db, solve_cx(written.scope), alias_bounds).is_ill_formed();
                if has_unmet_bound {
                    None
                } else {
                    let nested: FxHashSet<_> = reported[written.nested_from..]
                        .iter()
                        .flatten()
                        .copied()
                        .collect();
                    let unmet = written
                        .valid_lowered(db)
                        .and_then(|ty| check_type_requirements(db, ty, written.scope, &nested))
                        .or_else(|| {
                            written
                                .requirements
                                .applications
                                .iter()
                                .find_map(|&application| {
                                    check_path_application(db, application, written.scope, &nested)
                                })
                        });
                    unmet.map(|unmet| {
                        diags.push(unmet_requirement_diag(
                            written.span.clone(),
                            unmet.predicate,
                            unmet.failure,
                            None,
                        ));
                        unmet.ty
                    })
                }
            }
        };
        reported.push(report);
    }
    diags
}

/// The bounds of the types written in an item outside its bodies.
#[derive(Debug, Clone, Default, PartialEq, Eq, SalsaValue)]
pub(crate) struct WrittenTypeBounds<'db> {
    /// Each part of a written type whose bounds don't hold, at the innermost.
    pub(crate) diags: Vec<TyDiagCollection<'db>>,
    /// The written types with such a part.
    ill_formed: Vec<crate::hir_def::TypeId<'db>>,
}

impl<'db> WrittenTypeBounds<'db> {
    /// Whether `hir_ty`, a type the item writes, has a part whose bounds
    /// don't hold. A check of what follows from the type doesn't add to
    /// that: a projection whose impl doesn't apply stays unresolved.
    pub(crate) fn is_ill_formed(&self, hir_ty: crate::hir_def::TypeId<'db>) -> bool {
        self.ill_formed.contains(&hir_ty)
    }
}

/// The bounds of every type written in `item` itself (`written_types`),
/// each checked where it is written under the item's bounds. No site that
/// writes a type checks its bounds, so none can forget to. A body's types
/// are checked with the body, under its assumptions (`TyCheckerFinalizer`).
pub(crate) fn written_type_bounds<'db>(
    db: &'db dyn HirAnalysisDb,
    item: ItemKind<'db>,
) -> &'db WrittenTypeBounds<'db> {
    written_type_bounds_query(db, WrittenTypeRegion::new(db, item))
}

#[salsa::tracked(returns(ref), cycle_initial = written_type_bounds_cycle_initial)]
fn written_type_bounds_query<'db>(
    db: &'db dyn HirAnalysisDb,
    region: WrittenTypeRegion<'db>,
) -> WrittenTypeBounds<'db> {
    let item = region.item(db);
    if matches!(item, ItemKind::Body(_)) {
        return WrittenTypeBounds::default();
    }
    let entries = written_types(db, item);
    let failures = written_bound_failures(db, entries, |scope| {
        (
            assumptions_at(db, scope),
            TraitSolveCx::new(db, scope).with_assumptions(param_env(db, enclosing_item(db, scope))),
        )
    });
    let ill_formed = entries
        .iter()
        .enumerate()
        .filter_map(|(idx, entry)| match entry {
            WrittenEntry::Type(written)
                if failures[written.nested_from..=idx]
                    .iter()
                    .any(Option::is_some) =>
            {
                Some(written.hir_ty)
            }
            _ => None,
        })
        .collect();
    WrittenTypeBounds {
        diags: failures
            .into_iter()
            .flatten()
            .map(|(_, diag)| diag)
            .collect(),
        ill_formed,
    }
}

fn written_type_bounds_cycle_initial<'db>(
    _db: &'db dyn HirAnalysisDb,
    _: salsa::Id,
    _region: WrittenTypeRegion<'db>,
) -> WrittenTypeBounds<'db> {
    WrittenTypeBounds::default()
}

/// The bound each type in `entries` (`written_types`) fails where it is
/// written, by entry, under the assumptions and solver `env` gives the
/// type's scope. A type is checked as fully applied, the trait of a
/// projection included, since normalization resolves a projection without
/// proving it. A type with a failing type nested in it isn't checked, so a
/// failure is reported once, at the innermost type that has it; nor is a
/// type with an error in it, which its site reports instead.
pub(super) fn written_bound_failures<'db>(
    db: &'db dyn HirAnalysisDb,
    entries: &[WrittenEntry<'db>],
    env: impl Fn(ScopeId<'db>) -> (PredicateListId<'db>, TraitSolveCx<'db>),
) -> Vec<Option<(WellFormedness<'db>, TyDiagCollection<'db>)>> {
    // Whether each entry, or a type nested in it, fails or has an error.
    let mut blocked: Vec<bool> = Vec::with_capacity(entries.len());
    let mut failures = Vec::with_capacity(entries.len());
    for entry in entries {
        let WrittenEntry::Type(written) = entry else {
            blocked.push(false);
            failures.push(None);
            continue;
        };
        if blocked[written.nested_from..].contains(&true) {
            blocked.push(true);
            failures.push(None);
            continue;
        }
        let (assumptions, solve_cx) = env(written.scope);
        let owned;
        let (ty, requirements) = match written.lowered {
            Some(ty) => (ty, &written.requirements),
            None => {
                owned = lower_hir_ty_with_requirements(
                    db,
                    written.hir_ty,
                    written.scope,
                    assumptions,
                    written.position,
                );
                (owned.0, &owned.1)
            }
        };
        let alias_failure = requirements.bounds.iter().find_map(|&bound| {
            let wf = check_goals_wf(db, solve_cx, &[bound]);
            wf.diag(db, written.span.clone(), true)
                .map(|diag| (wf, diag))
        });
        let failure = alias_failure.or_else(|| {
            let resolved = (!ty.has_invalid(db)).then_some(ty);
            if !requirements.formed_types.is_empty() {
                let wf = check_written_type_wf(
                    db,
                    solve_cx,
                    resolved,
                    &requirements.formed_types,
                    written.scope,
                    assumptions,
                );
                return wf
                    .diag(db, written.span.clone(), true)
                    .map(|diag| (wf, diag));
            }
            let normalized = resolved
                .filter(|ty| ty.has_projection(db))
                .map(|ty| normalize_ty(db, ty, written.scope, assumptions));
            let resolved = resolved.filter(|_| !normalized.is_some_and(|n| n.has_invalid(db)));
            let wf = check_ty_wf(db, solve_cx, resolved?);
            wf.diag(db, written.span.clone(), true)
                .map(|diag| (wf, diag))
                .or_else(|| {
                    normalized
                        .filter(|&n| resolved.is_some() && n != ty)
                        .and_then(|n| {
                            let wf = check_ty_wf(db, solve_cx, n);
                            wf.diag(db, written.span.clone(), true)
                                .map(|diag| (wf, diag))
                        })
                })
        });
        // Not every error makes a type invalid, as a function named as a type
        // doesn't. Const-like generic arguments cannot be checked via
        // `check_written_ty` because it lowers in `TypePosition::Type`.
        let is_const_generic_arg = written.position == TypePosition::GenericArg
            && matches!(ty.data(db), TyData::ConstTy(_));
        let has_error = failure.is_some()
            && !is_const_generic_arg
            && written.ty_span.clone().is_some_and(|span| {
                let diags = check_written_ty(
                    db,
                    written.scope,
                    written.hir_ty,
                    span,
                    assumptions,
                    ConstBodyLowering::Eager,
                );
                has_non_visibility_written_ty_error(&diags)
            });
        blocked.push(failure.is_some());
        failures.push(failure.filter(|_| !has_error));
    }
    failures
}

pub(super) enum TypeDefaultConstSlots {
    All,
    RefusedFamilies,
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
    slots: TypeDefaultConstSlots,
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
        slots: TypeDefaultConstSlots,
        found: Vec<(Body<'db>, TyId<'db>)>,
    }
    impl<'db> Visitor<'db> for Finder<'db> {
        fn visit_ty(
            &mut self,
            ctxt: &mut VisitorCtxt<'db, LazyTySpan<'db>>,
            hir_ty: crate::hir_def::TypeId<'db>,
        ) {
            if let Some((path, trait_)) = refused_family_path(
                self.db,
                hir_ty,
                ctxt.scope(),
                || self.assumptions,
                &LoweringContext::deferred(),
            ) {
                if let Some(parent) = path.parent(self.db) {
                    self.found.extend(trait_ref_const_args(
                        self.db,
                        parent,
                        ctxt.scope(),
                        self.assumptions,
                    ));
                }
                let params = refused_family_params(
                    self.db,
                    trait_,
                    path,
                    ctxt.scope(),
                    self.assumptions,
                    &LoweringContext::deferred(),
                );
                // A refused key does not invalidate the types of constants
                // written in its known slots, including nested written types.
                let slots = std::mem::replace(&mut self.slots, TypeDefaultConstSlots::All);
                walk_refused_family(self, ctxt, path, |this, ctxt, slot, body| {
                    if let Some(expected) = params
                        .get(slot)
                        .and_then(Option::as_ref)
                        .and_then(|param| param.expected)
                    {
                        this.found.push((body, expected));
                    } else {
                        crate::visitor::walk_body(this, ctxt, body);
                    }
                });
                self.slots = slots;
                return;
            }
            if matches!(self.slots, TypeDefaultConstSlots::All) {
                self.found.extend(written_const_args(
                    self.db,
                    hir_ty,
                    ctxt.scope(),
                    self.assumptions,
                ));
            }
            walk_type(self, ctxt, hir_ty);
        }

        fn visit_trait_ref(
            &mut self,
            ctxt: &mut VisitorCtxt<'db, LazyTraitRefSpan<'db>>,
            trait_ref: TraitRefId<'db>,
        ) {
            if matches!(self.slots, TypeDefaultConstSlots::All)
                && let Some(path) = trait_ref.path(self.db).to_opt()
            {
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
        slots,
        found: Vec::new(),
    };
    finder.visit_ty(&mut VisitorCtxt::new(db, scope, span), hir_ty);
    finder.found
}

/// The path of a trait family whose trait has a const parameter whose
/// declared type is not plain. Such a family is refused from HIR without
/// evaluating the trait's parameters or defaults, so const-requirement
/// collection must not resolve its trait path either.
fn refused_family_path<'db>(
    db: &'db dyn HirAnalysisDb,
    hir_ty: crate::hir_def::TypeId<'db>,
    scope: ScopeId<'db>,
    assumptions: impl FnOnce() -> PredicateListId<'db>,
    lowering_cx: &LoweringContext<'db>,
) -> Option<(PathId<'db>, crate::hir_def::Trait<'db>)> {
    let crate::hir_def::TypeKind::TraitFamily(Partial::Present(reference)) = hir_ty.data(db) else {
        return None;
    };
    let path = reference.path(db).to_opt()?;
    let trait_ = resolve_valid_trait_path(db, path, scope, assumptions(), lowering_cx)?;
    first_non_plain_const_param(db, trait_).map(|_| (path, trait_))
}

/// Visits the written slots of a refused reference without checking the
/// parameter-dependent trait application. Const bodies use their own slot's
/// declaration when it can supply a type.
fn walk_refused_family<'db, V: crate::visitor::Visitor<'db>>(
    visitor: &mut V,
    ctxt: &mut crate::visitor::VisitorCtxt<'db, crate::span::types::LazyTySpan<'db>>,
    path: PathId<'db>,
    mut const_body: impl FnMut(
        &mut V,
        &mut crate::visitor::VisitorCtxt<'db, crate::span::item::LazyBodySpan<'db>>,
        usize,
        Body<'db>,
    ),
) {
    use crate::visitor::{VisitorCtxt, walk_path};
    let db = ctxt.db();
    let Some(span) = ctxt.span() else { return };
    let span = span.into_trait_family_type().trait_ref().path();
    let scope = ctxt.scope();
    if let Some(parent) = path.parent(db) {
        walk_path(
            visitor,
            &mut VisitorCtxt::new(db, scope, span.clone()),
            parent,
        );
    }
    let args_span = span.segment(path.segment_index(db)).generic_args();
    let mut slot = 0;
    for (index, arg) in path.generic_args(db).data(db).iter().enumerate() {
        if let GenericArg::Const(arg) = arg {
            if let Some(body) = arg.value.to_opt() {
                const_body(visitor, &mut VisitorCtxt::with_body(db, body), slot, body);
            }
        } else {
            visitor.visit_generic_arg(
                &mut VisitorCtxt::new(db, scope, args_span.clone().arg(index)),
                arg,
            );
        }
        slot += usize::from(!matches!(arg, GenericArg::AssocType(_)));
    }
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
            let lowered = lower_hir_ty_with_resolutions(
                db,
                hir_ty,
                scope,
                assumptions,
                TypePosition::Type,
                ConstBodyLowering::Deferred,
            );
            segment_const_args(db, *path, &lowered.resolutions)
        }
        _ => Vec::new(),
    }
}

#[test]
fn recursive_call_preserves_swapped_alias_operand() {
    let mut db = crate::test_db::HirAnalysisTestDb::default();
    let file = db.new_stand_alone(
        "swap.fe".into(),
        "fn swap<T, U>(_ t: Type, _ done: bool) -> Type {
            type Pair<X, Y = (U, X)> = (T, X, Y)
            if done { Pair<t> } else { swap<U, T>(U, true) }
        }",
    );
    let (module, _) = db.top_mod(file);
    let func = module.all_funcs(&db)[0];
    let &[t, u] = collect_generic_params(&db, func.into()).params(&db) else {
        panic!()
    };
    let alias = lower_type_alias(&db, module.all_type_aliases(&db)[0]);
    let swapped = CompleteSubst::for_owner(&db, func.into(), vec![u, t]).unwrap();
    // In the recursive call, the callee's T has already evaluated to U.
    let actual = instantiate_constructed_alias(
        &db,
        alias,
        Some(&swapped),
        &[u],
        func.scope(),
        func.scope(),
        PredicateListId::empty_list(&db),
    );
    let default = TyId::tuple_with_elems(&db, &[t, u]);
    assert_eq!(
        match actual {
            ConstructedAliasInstantiation::Ready {
                ty, pending: None, ..
            } => Some(ty),
            ConstructedAliasInstantiation::Ready {
                pending: Some(_), ..
            }
            | ConstructedAliasInstantiation::Invalid => None,
        },
        Some(TyId::tuple_with_elems(&db, &[u, u, default]))
    );
}

#[test]
fn constructed_alias_specializes_captured_generics_in_recorded_alias_bounds() {
    let mut db = crate::test_db::HirAnalysisTestDb::default();
    let file = db.new_stand_alone(
        "captured_alias_bound.fe".into(),
        "trait Rel<T> {}
        struct Plain {}
        impl Rel<u256> for Plain {}
        fn f<T, U: Rel<T>>() -> Type {
            type E<V: Rel<T>> = u256
            type Outer<X, Y = E<X>> = u256
            Outer<U>
        }",
    );
    let (module, _) = db.top_mod(file);
    let func = module.all_funcs(&db)[0];
    let &[t, u] = collect_generic_params(&db, func.into()).params(&db) else {
        panic!()
    };
    let outer = module
        .all_type_aliases(&db)
        .iter()
        .copied()
        .find(|alias| {
            alias
                .name(&db)
                .to_opt()
                .is_some_and(|name| name.data(&db) == "Outer")
        })
        .expect("Outer alias");
    let outer = lower_type_alias(&db, outer);
    let plain = module.all_structs(&db)[0];
    let plain_ty = TyId::adt(&db, crate::core::adt_lower::lower_adt(&db, plain.into()));
    let u256_ty = TyId::u256(&db);
    let bool_ty = TyId::bool(&db);

    let ok_subst = CompleteSubst::for_owner(&db, func.into(), vec![u256_ty, plain_ty]).unwrap();
    let ok = instantiate_constructed_alias(
        &db,
        outer,
        Some(&ok_subst),
        &[plain_ty],
        func.scope(),
        func.scope(),
        PredicateListId::empty_list(&db),
    );
    assert!(matches!(
        ok,
        ConstructedAliasInstantiation::Ready { pending: None, .. }
    ));

    let bad_subst = CompleteSubst::for_owner(&db, func.into(), vec![bool_ty, plain_ty]).unwrap();
    let bad = instantiate_constructed_alias(
        &db,
        outer,
        Some(&bad_subst),
        &[plain_ty],
        func.scope(),
        func.scope(),
        PredicateListId::empty_list(&db),
    );
    assert!(matches!(bad, ConstructedAliasInstantiation::Invalid));

    let rel_trait = module.all_traits(&db)[0];
    let swapped = CompleteSubst::for_owner(&db, func.into(), vec![u, t]).unwrap();
    let assumed = PredicateListId::new(
        &db,
        vec![TraitInstId::new_simple(&db, rel_trait, vec![t, u])],
    );
    let swap_ok = instantiate_constructed_alias(
        &db,
        outer,
        Some(&swapped),
        &[t],
        func.scope(),
        func.scope(),
        assumed,
    );
    assert!(matches!(
        swap_ok,
        ConstructedAliasInstantiation::Ready { pending: None, .. }
    ));
}
