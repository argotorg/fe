use salsa::SalsaValue;

use crate::analysis::HirAnalysisDb;
use crate::analysis::semantic::{SemanticInstanceKey, instance::row_expansion_for_key};
use crate::analysis::ty::corelib::{
    AssetIntrinsic, CtfeExternIntrinsic, ctfe_extern_intrinsic_kind,
};
use crate::analysis::ty::diagnostics::{BodyDiag, FuncBodyDiag};
use crate::analysis::ty::effects::{EffectKeyKind, rows::RowExpansion};
use crate::analysis::ty::trait_resolution::TraitSolveCx;
use crate::analysis::ty::ty_check::{BodyOwner, Callable, EffectParamSite, TypedBody};
use crate::analysis::ty::ty_def::{BorrowKind, InvalidCause, TyId};
use crate::hir_def::{
    Body, CallableDef, Cond, CondId, Expr, ExprId, Func, ItemKind, Partial, Pat, Stmt, StmtId,
    scope_graph::ScopeId,
};
use crate::semantic::{EffectEnvView, EffectRequirement, EffectRequirementKey};
use crate::span::DynLazySpan;

/// Orthogonal compile-time root capability flags.
#[derive(Debug, Clone, Copy, Default, PartialEq, Eq, Hash, SalsaValue)]
pub struct EvalCaps {
    pub reflect: bool,
    pub assets: bool,
}

impl EvalCaps {
    pub const NONE: Self = Self {
        reflect: false,
        assets: false,
    };
    pub const REFLECT: Self = Self {
        reflect: true,
        assets: false,
    };
    pub const ASSETS: Self = Self {
        reflect: false,
        assets: true,
    };
    pub const REFLECT_AND_ASSETS: Self = Self {
        reflect: true,
        assets: true,
    };

    pub const fn merge(self, other: Self) -> Self {
        Self {
            reflect: self.reflect || other.reflect,
            assets: self.assets || other.assets,
        }
    }
}

/// Execution capability profile for compile-time evaluation.
///
/// A profile governs what a callee or instance may do when entered at compile
/// time. `const fn` declarations are checked eagerly once for every possible
/// instantiation under their declared profile (defaulting to
/// [`EvalProfile::PureType`]), whereas ordinary `fn` items are admitted per
/// instantiation when actually called at compile time.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash, SalsaValue)]
pub enum EvalProfile {
    /// Pure compile-time evaluation for types, constants, array lengths,
    /// `where` predicates, and opportunistic folding of pure `const fn` calls.
    PureType,
    /// Compile-time reflection profile extending [`EvalProfile::PureType`] with
    /// strict queries over finished `Type` values (`core::reflect::*`).
    Reflect,
    /// Compile-time manifest asset-opening profile (`core::asset::Assets`).
    Assets,
    /// Combined compile-time reflection and manifest asset-opening profile.
    ReflectAndAssets,
}

impl EvalProfile {
    pub const fn from_caps(caps: EvalCaps) -> Self {
        match (caps.reflect, caps.assets) {
            (false, false) => Self::PureType,
            (true, false) => Self::Reflect,
            (false, true) => Self::Assets,
            (true, true) => Self::ReflectAndAssets,
        }
    }

    pub const fn caps(self) -> EvalCaps {
        match self {
            Self::PureType => EvalCaps::NONE,
            Self::Reflect => EvalCaps::REFLECT,
            Self::Assets => EvalCaps::ASSETS,
            Self::ReflectAndAssets => EvalCaps::REFLECT_AND_ASSETS,
        }
    }

    /// Returns `true` when this profile grants compile-time reflection queries.
    pub const fn allows_reflection(self) -> bool {
        self.caps().reflect
    }

    /// Returns `true` when this profile grants compile-time manifest asset opening.
    pub const fn allows_assets(self) -> bool {
        self.caps().assets
    }

    /// Returns `true` when this profile allows inspecting `Type` values or
    /// reading manifest assets, which breaks `PureType` parametricity and
    /// requires gating on closed types.
    pub const fn is_inspecting(self) -> bool {
        self.allows_reflection() || self.allows_assets()
    }

    pub const fn name(self) -> &'static str {
        match self {
            Self::PureType => "PureType",
            Self::Reflect => "Reflect",
            Self::Assets => "Assets",
            Self::ReflectAndAssets => "Reflect+Assets",
        }
    }
}

/// Classify one resolved, immutable requirement against the concrete
/// compile-time provider. Implementing an unrelated trait grants no authority.
pub(crate) fn root_effect_caps<'db>(
    db: &'db dyn HirAnalysisDb,
    scope: ScopeId<'db>,
    root: TyId<'db>,
    key: EffectRequirementKey<'db>,
) -> Option<EvalCaps> {
    use super::{
        corelib::resolve_core_trait,
        instantiate_trait_self,
        normalize::normalize_ty,
        trait_resolution::{PredicateListId, goal_holds},
    };
    match key {
        EffectRequirementKey::Type(ty) => {
            let ty = normalize_ty(db, ty, scope, PredicateListId::empty_list(db));
            (ty == root).then_some(EvalCaps::REFLECT_AND_ASSETS)
        }
        EffectRequirementKey::Trait(inst) => {
            let def = Some(inst.def(db));
            let caps = if def == resolve_core_trait(db, scope, &["reflect", "Reflect"]) {
                EvalCaps::REFLECT
            } else if def == resolve_core_trait(db, scope, &["asset", "Assets"]) {
                EvalCaps::ASSETS
            } else {
                return None;
            };
            let goal = instantiate_trait_self(db, inst, root);
            goal_holds(db, TraitSolveCx::new(db, scope), goal).then_some(caps)
        }
        EffectRequirementKey::Row(_) | EffectRequirementKey::Other => None,
    }
}

fn const_root_capabilities(db: &dyn HirAnalysisDb, const_: crate::hir_def::Const<'_>) -> EvalCaps {
    super::ty_check::resolve_const_effects(db, const_).caps
}

/// Resolves the evaluation profile for the enclosing `const` item of `scope`
/// based on its root capabilities (`const ... uses (...)`), defaulting to
/// [`EvalProfile::PureType`].
///
/// Plain `const` items, type positions, array lengths, and `where` predicates
/// remain strictly [`EvalProfile::PureType`].
pub(crate) fn requested_eval_profile_for_scope(
    db: &dyn HirAnalysisDb,
    scope: ScopeId<'_>,
) -> EvalProfile {
    let current = match scope {
        ScopeId::Item(item) => Some(item),
        _ => scope.parent_item(db),
    };
    if let Some(item) = current {
        match item {
            ItemKind::Body(body) => {
                if let Some(ItemKind::Const(const_)) = body.scope().parent_item(db)
                    && const_.body(db).to_opt() == Some(body)
                {
                    return EvalProfile::from_caps(const_root_capabilities(db, const_));
                }
                return EvalProfile::PureType;
            }
            ItemKind::Const(const_) => {
                return EvalProfile::from_caps(const_root_capabilities(db, const_));
            }
            _ => return EvalProfile::PureType,
        }
    }
    EvalProfile::PureType
}

/// Resolves the evaluation profile for the `const` item owning `body`,
/// defaulting to [`EvalProfile::PureType`].
pub(crate) fn requested_eval_profile_for_body(
    db: &dyn HirAnalysisDb,
    body: Body<'_>,
) -> EvalProfile {
    requested_eval_profile_for_scope(db, body.scope())
}

/// Resolves the evaluation profile for `owner`, defaulting to
/// [`EvalProfile::PureType`].
pub(crate) fn requested_eval_profile_for_owner(
    db: &dyn HirAnalysisDb,
    owner: BodyOwner<'_>,
) -> EvalProfile {
    match owner {
        BodyOwner::Const(const_) => EvalProfile::from_caps(const_root_capabilities(db, const_)),
        BodyOwner::ModGenerate { .. } => EvalProfile::ReflectAndAssets,
        BodyOwner::AnonConstBody { body, .. } => requested_eval_profile_for_body(db, body),
        _ => EvalProfile::PureType,
    }
}

/// Admission outcome for calling a function under an `EvalProfile`.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(crate) enum CalleeAdmission {
    /// Function body or whitelisted compile-time intrinsic can execute.
    Executable,
    /// Declared `extern const fn` without an intrinsic implementation:
    /// allowed in symbolic type-level terms, returns `NotConstEvaluable`
    /// if forced to a concrete value.
    SymbolicExtern,
    /// External function outside the profile's capability set.
    DisallowedExtern,
    /// Intrinsic requires a higher capability profile than the active one.
    CapabilityDenied { required: EvalProfile },
    /// Function declares effects not provided by this profile.
    UnsupportedEffects,
}

/// Expanded effect-row admission outcome for an instantiated body under an
/// `EvalProfile`.
pub(crate) enum InstanceEffects<'db> {
    Pure,
    MemoryProviders,
    Unsupported,
    Blocked(TyId<'db>),
}

impl EvalProfile {
    /// Classifies whether `callee` may be called or evaluated under `self`.
    pub(crate) fn admit_func(
        self,
        db: &dyn HirAnalysisDb,
        func: Func<'_>,
        mode: Option<BorrowKind>,
    ) -> CalleeAdmission {
        if func.is_extern(db) {
            if func.has_effects(db) {
                CalleeAdmission::UnsupportedEffects
            } else {
                match ctfe_extern_intrinsic_kind(db, func) {
                    Some(CtfeExternIntrinsic::Reflect(_)) => {
                        if self.allows_reflection() {
                            CalleeAdmission::Executable
                        } else {
                            CalleeAdmission::CapabilityDenied {
                                required: EvalProfile::Reflect,
                            }
                        }
                    }
                    Some(CtfeExternIntrinsic::Asset(AssetIntrinsic::Open)) => {
                        if self.allows_assets() {
                            CalleeAdmission::Executable
                        } else {
                            CalleeAdmission::CapabilityDenied {
                                required: EvalProfile::Assets,
                            }
                        }
                    }
                    Some(_) => CalleeAdmission::Executable,
                    None if func.is_const(db) => CalleeAdmission::SymbolicExtern,
                    None => CalleeAdmission::DisallowedExtern,
                }
            }
        } else if const_effects_supported(db, func, mode) {
            CalleeAdmission::Executable
        } else {
            CalleeAdmission::UnsupportedEffects
        }
    }

    /// Classifies an instantiated function or closure's expanded effects under
    /// `self`. A row introduces no slot of its own: every expanded component
    /// must be an admitted memory provider or block on an uninstantiated type.
    pub(crate) fn admit_instance_effects<'db>(
        self,
        db: &'db dyn HirAnalysisDb,
        key: SemanticInstanceKey<'db>,
    ) -> InstanceEffects<'db> {
        match self {
            Self::PureType | Self::Reflect | Self::Assets | Self::ReflectAndAssets => {
                let requirements = match key.owner(db) {
                    BodyOwner::Func(func, mode) => const_fn_requirements(db, func, mode),
                    BodyOwner::Closure { def, .. } => {
                        let requirements =
                            EffectEnvView::new(EffectParamSite::Closure(def)).requirements(db);
                        requirements
                            .iter()
                            .all(const_declaration_requirement)
                            .then_some(requirements)
                    }
                    _ => None,
                };
                let Some(requirements) = requirements else {
                    return InstanceEffects::Unsupported;
                };
                let has_providers = requirements.iter().any(memory_effect_requirement);
                if requirements
                    .iter()
                    .any(|requirement| requirement.key.key_row().is_some())
                {
                    return classify_expanded_effects(
                        db,
                        row_expansion_for_key(db, key),
                        has_providers,
                    );
                }
                provider_effects(has_providers)
            }
        }
    }
}

fn memory_effect_requirement(requirement: &EffectRequirement<'_>) -> bool {
    matches!(
        requirement.key,
        EffectRequirementKey::Trait(_) | EffectRequirementKey::Type(_)
    )
}

fn const_declaration_requirement(requirement: &EffectRequirement<'_>) -> bool {
    matches!(
        requirement.key,
        EffectRequirementKey::Trait(_)
            | EffectRequirementKey::Type(_)
            | EffectRequirementKey::Row(_)
    )
}

fn const_fn_requirements<'db>(
    db: &'db dyn HirAnalysisDb,
    func: Func<'db>,
    mode: Option<BorrowKind>,
) -> Option<Vec<EffectRequirement<'db>>> {
    if !func.has_effects(db) {
        return Some(Vec::new());
    }
    if func.is_extern(db) {
        return None;
    }
    let requirements = EffectEnvView::new(EffectParamSite::Func(func, mode)).requirements(db);
    (requirements.len() == func.effects(db).data(db).len()
        && requirements.iter().all(const_declaration_requirement))
    .then_some(requirements)
}

fn classify_expanded_effects<'db>(
    db: &'db dyn HirAnalysisDb,
    expansion: &RowExpansion<'db>,
    mut has_providers: bool,
) -> InstanceEffects<'db> {
    if expansion.instantiation_failed {
        return InstanceEffects::Unsupported;
    }
    let mut dependency = None;
    for row in expansion.abstract_rows.iter().map(|&(_, row)| row).chain(
        expansion
            .components
            .iter()
            .filter_map(|component| component.requirement.key.key_row()),
    ) {
        let Some(ty) = row
            .inst
            .args(db)
            .iter()
            .copied()
            .chain(row.inst.assoc_type_bindings(db).values().copied())
            .find(|ty| ty.has_param(db) || ty.has_var(db) || ty.has_projection(db))
        else {
            return InstanceEffects::Unsupported;
        };
        dependency.get_or_insert(ty);
    }
    for component in &expansion.components {
        if memory_effect_requirement(&component.requirement) {
            has_providers = true;
        } else if component.requirement.key.key_row().is_none() {
            return InstanceEffects::Unsupported;
        }
    }
    if let Some(dependency) = dependency {
        return InstanceEffects::Blocked(dependency);
    }
    provider_effects(has_providers)
}

fn provider_effects<'db>(has_providers: bool) -> InstanceEffects<'db> {
    if has_providers {
        InstanceEffects::MemoryProviders
    } else {
        InstanceEffects::Pure
    }
}

/// `PureType` admits frame-local memory providers for trait- and type-keyed
/// effects (immutable or mutable) plus effect rows expanded per instance, while
/// rejecting external effectful functions and non-memory providers at call
/// sites and in CTFE.
pub(crate) fn const_effects_supported(
    db: &dyn HirAnalysisDb,
    func: Func<'_>,
    mode: Option<BorrowKind>,
) -> bool {
    const_fn_requirements(db, func, mode).is_some()
}

/// Whether closures inside `body` resolve to a valid enclosing owner
/// (a function body or a named `const` item's body, not an anonymous const
/// expression such as an array length or `where` predicate).
pub(crate) fn body_supports_const_closures(db: &dyn HirAnalysisDb, body: Body<'_>) -> bool {
    body.containing_func(db)
        .is_some_and(|func| func.body(db) == Some(body))
        || matches!(
            body.scope().parent_item(db),
            Some(crate::hir_def::ItemKind::Const(const_)) if const_.body(db).to_opt() == Some(body)
        )
}

/// Declaration-time admission check for `const fn` bodies: verifies that all
/// instantiations satisfy `EvalProfile::PureType` regardless of generic
/// parameters. Ordinary functions omit this check and are verified per
/// instantiation when evaluated at compile time.
pub(crate) fn check_const_fn_body<'db>(
    db: &'db dyn HirAnalysisDb,
    func: Func<'db>,
    mode: Option<BorrowKind>,
    typed_body: &TypedBody<'db>,
) -> Vec<FuncBodyDiag<'db>> {
    let Some(body) = func.body(db) else {
        return Vec::new();
    };

    let mut diags = ConstFnChecker::run(db, body, typed_body, EvalProfile::PureType, true).diags;
    if const_fn_requirements(db, func, mode).is_none() {
        diags.insert(
            0,
            BodyDiag::ConstFnEffectsNotAllowed(func.span().effects().into()).into(),
        );
    }
    diags
}

/// Shared const-language checks for function bodies and declaration predicates.
pub(crate) fn check_const_body_expressions<'db>(
    db: &'db dyn HirAnalysisDb,
    body: Body<'db>,
    typed_body: &TypedBody<'db>,
) -> Vec<FuncBodyDiag<'db>> {
    let profile = requested_eval_profile_for_body(db, body);
    ConstFnChecker::run(db, body, typed_body, profile, false).diags
}

/// The first call that a constant may not make, as the failure evaluation
/// reports at that call. A generic constant waits on its parameters before
/// reaching such a call, so constants are held to the const language before
/// they are evaluated, as `const fn` bodies are.
pub(crate) fn const_body_language_failure<'db>(
    db: &'db dyn HirAnalysisDb,
    body: Body<'db>,
    typed_body: &TypedBody<'db>,
    allow_closures: bool,
) -> Option<InvalidCause<'db>> {
    let profile = requested_eval_profile_for_body(db, body);
    ConstFnChecker::run(db, body, typed_body, profile, allow_closures).failure
}

struct ConstFnChecker<'db, 'a> {
    db: &'db dyn HirAnalysisDb,
    body: Body<'db>,
    typed_body: &'a TypedBody<'db>,
    profile: EvalProfile,
    allow_closures: bool,
    diags: Vec<FuncBodyDiag<'db>>,
    failure: Option<InvalidCause<'db>>,
}

impl<'db, 'a> ConstFnChecker<'db, 'a> {
    fn run(
        db: &'db dyn HirAnalysisDb,
        body: Body<'db>,
        typed_body: &'a TypedBody<'db>,
        profile: EvalProfile,
        allow_closures: bool,
    ) -> Self {
        let mut checker = Self {
            db,
            body,
            typed_body,
            profile,
            allow_closures,
            diags: Vec::new(),
            failure: None,
        };
        checker.check_expr(body.expr(db));
        checker
    }

    fn push(&mut self, diag: BodyDiag<'db>, failure: InvalidCause<'db>) {
        self.diags.push(diag.into());
        self.failure.get_or_insert(failure);
    }

    /// Reports a callee that cannot be called under `self.profile` at `site`,
    /// and returns whether it reported one.
    fn check_callable(
        &mut self,
        primary: DynLazySpan<'db>,
        site: ExprId,
        callable: &Callable<'db>,
    ) -> bool {
        let Some(callee) = self.callable_func(callable) else {
            return false;
        };

        let (body, expr) = (self.body, site);
        let (diag, failure) = match self.profile.admit_func(self.db, callee, callable.mode()) {
            CalleeAdmission::Executable | CalleeAdmission::SymbolicExtern => return false,
            CalleeAdmission::DisallowedExtern => (
                BodyDiag::ConstFnNonConstCall {
                    primary,
                    callee: callable.callable_def(),
                },
                InvalidCause::ConstEvalNonConstCall { body, expr },
            ),
            CalleeAdmission::CapabilityDenied { required } => (
                BodyDiag::ConstFnCapabilityDenied {
                    primary,
                    callee: callable.callable_def(),
                    required,
                },
                InvalidCause::ConstEvalCapabilityDenied {
                    body,
                    expr,
                    required,
                },
            ),
            CalleeAdmission::UnsupportedEffects => (
                BodyDiag::ConstFnEffectfulCall {
                    primary,
                    callee: callable.callable_def(),
                },
                InvalidCause::ConstEvalUnsupported { body, expr },
            ),
        };
        self.push(diag, failure);
        true
    }

    fn callable_func(&self, callable: &Callable<'db>) -> Option<Func<'db>> {
        let CallableDef::Func(func) = callable.callable_def() else {
            return None;
        };
        if let Some(method) = callable.selected_method(
            self.db,
            TraitSolveCx::new(self.db, self.body.scope())
                .with_assumptions(self.typed_body.assumptions()),
        ) && let Some(impl_func) = method.body()
        {
            return Some(impl_func);
        }
        Some(func)
    }

    fn check_call_target(&mut self, expr: ExprId) {
        let Some(callable) = self.typed_body.callable_expr(expr) else {
            return;
        };
        // One diagnostic per call: the providers a call passes are checked
        // only when the callee itself may be called.
        if self.check_callable(expr.span(self.body).into(), expr, callable) {
            return;
        }
        if self.typed_body.call_effect_args(expr).is_some_and(|args| {
            args.iter().any(|arg| {
                !matches!(
                    arg.key_kind,
                    EffectKeyKind::Trait | EffectKeyKind::Type | EffectKeyKind::Row
                ) || arg.provider.is_some_and(|space| {
                    space != crate::analysis::ty::provider::AddressSpace::Memory
                })
            })
        }) {
            self.push(
                BodyDiag::ConstFnEffectfulCall {
                    primary: expr.span(self.body).into(),
                    callee: callable.callable_def(),
                },
                InvalidCause::ConstEvalUnsupported {
                    body: self.body,
                    expr,
                },
            );
        }
    }

    fn check_stmt(&mut self, stmt: StmtId) {
        let Partial::Present(stmt_data) = stmt.data(self.db, self.body) else {
            return;
        };

        match stmt_data {
            Stmt::Let(pat, _ty, init, else_) => {
                self.check_let_pat(*pat);
                for expr in init.iter().chain(else_) {
                    self.check_expr(*expr);
                }
            }
            Stmt::For(pat, iter, body, _) => {
                self.check_let_pat(*pat);
                self.check_expr(*iter);
                if let Some(plan) = self.typed_body.for_loop_plan(stmt) {
                    let span: DynLazySpan<'db> = stmt.span(self.body).into();
                    for call in &plan.calls {
                        self.check_callable(span.clone(), *iter, &call.callable);
                    }
                }
                self.check_expr(*body);
            }
            Stmt::While(cond, body) => {
                self.check_cond(*cond);
                self.check_expr(*body);
            }
            Stmt::Continue | Stmt::Break => {}
            Stmt::Return(expr) => {
                if let Some(expr) = expr {
                    self.check_expr(*expr);
                }
            }
            Stmt::Yield(expr) | Stmt::Expr(expr) | Stmt::Loop(expr) => self.check_expr(*expr),
        }
    }

    fn check_let_pat(&mut self, pat: crate::hir_def::PatId) {
        let Partial::Present(pat_data) = pat.data(self.db, self.body) else {
            return;
        };

        match pat_data {
            Pat::WildCard | Pat::Rest => {}
            Pat::Lit(_) | Pat::Path(_, _) => {}
            Pat::Tuple(elems) | Pat::PathTuple(_, elems) => {
                elems.iter().for_each(|elem| self.check_let_pat(*elem));
            }
            Pat::Record(_, fields) => fields
                .iter()
                .for_each(|field| self.check_let_pat(field.pat)),
            Pat::Or(lhs, rhs) => {
                self.check_let_pat(*lhs);
                self.check_let_pat(*rhs);
            }
        }
    }

    fn check_expr(&mut self, expr: ExprId) {
        let Partial::Present(expr_data) = expr.data(self.db, self.body) else {
            return;
        };

        match expr_data {
            Expr::Lit(
                crate::hir_def::LitKind::Int(_)
                | crate::hir_def::LitKind::Bool(_)
                | crate::hir_def::LitKind::String(_)
                | crate::hir_def::LitKind::Byte(_),
            )
            | Expr::Path(_) => {}

            Expr::Block(stmts, _) => stmts.iter().for_each(|stmt| self.check_stmt(*stmt)),

            Expr::Closure { body, .. } if self.allow_closures => self.check_expr(*body),
            Expr::Closure { .. } => self.push(
                BodyDiag::ClosureInConstContext {
                    primary: expr.span(self.body).into(),
                },
                InvalidCause::ConstEvalUnsupported {
                    body: self.body,
                    expr,
                },
            ),

            Expr::Bin(lhs, rhs, _) => {
                self.check_expr(*lhs);
                self.check_expr(*rhs);
                self.check_call_target(expr);
            }

            Expr::Un(inner, _) => {
                self.check_expr(*inner);
                self.check_call_target(expr);
            }

            Expr::Field(inner, _)
            | Expr::ArrayRep(inner, _)
            | Expr::Cast(inner, _)
            | Expr::Try(inner) => {
                self.check_expr(*inner);
            }

            Expr::If(cond, then, else_) => {
                self.check_cond(*cond);
                self.check_expr(*then);
                if let Some(else_) = else_ {
                    self.check_expr(*else_);
                }
            }
            Expr::Call(_, args) => {
                // A callable value's call runs a method on the callee.
                if let Some(callee) = self.typed_body.call_receiver(self.db, expr) {
                    self.check_expr(callee);
                }
                args.iter().for_each(|arg| self.check_expr(arg.expr));
                self.check_call_target(expr);
            }
            Expr::UnsupportedMacroCall => {}
            Expr::Assert(args) => args.iter().for_each(|arg| self.check_expr(arg.expr)),
            Expr::MethodCall(receiver, _name, _generic_args, args) => {
                self.check_expr(*receiver);
                args.iter().for_each(|arg| self.check_expr(arg.expr));
                self.check_call_target(expr);
            }
            Expr::Match(scrutinee, arms) => {
                self.check_expr(*scrutinee);
                if let Some(arms) = arms.clone().to_opt() {
                    arms.iter().for_each(|arm| {
                        self.check_match_pat(arm.pat);
                        self.check_expr(arm.body);
                    });
                }
            }
            Expr::Assign(lhs, rhs) | Expr::AugAssign(lhs, rhs, _) => {
                self.check_expr(*lhs);
                self.check_expr(*rhs);
                self.check_call_target(expr);
            }
            Expr::With(bindings, body) => {
                for binding in bindings {
                    self.check_expr(binding.value);
                }
                self.check_expr(*body);
            }
            Expr::RecordInit(_path, fields) => {
                fields.iter().for_each(|field| self.check_expr(field.expr));
            }

            Expr::Tuple(elems) | Expr::Array(elems) => {
                elems.iter().for_each(|elem| self.check_expr(*elem));
            }
            Expr::ItemQuote { holes, .. } => {
                holes.iter().for_each(|(hole, _)| self.check_expr(*hole));
            }
        }
    }

    fn check_cond(&mut self, cond: CondId) {
        let Partial::Present(cond_data) = cond.data(self.db, self.body) else {
            return;
        };

        match cond_data {
            Cond::Expr(expr) => self.check_expr(*expr),
            Cond::Let(pat, value) => {
                self.check_let_pat(*pat);
                self.check_expr(*value);
            }
            Cond::Bin(lhs, rhs, _) => {
                self.check_cond(*lhs);
                self.check_cond(*rhs);
            }
        }
    }

    fn check_match_pat(&mut self, pat: crate::hir_def::PatId) {
        let Partial::Present(pat_data) = pat.data(self.db, self.body) else {
            return;
        };

        match pat_data {
            Pat::WildCard | Pat::Rest => {}
            Pat::Lit(_) | Pat::Path(_, _) => {}
            Pat::Tuple(elems) | Pat::PathTuple(_, elems) => {
                elems.iter().for_each(|elem| self.check_match_pat(*elem));
            }
            Pat::Record(_, fields) => fields
                .iter()
                .for_each(|field| self.check_match_pat(field.pat)),
            Pat::Or(lhs, rhs) => {
                self.check_match_pat(*lhs);
                self.check_match_pat(*rhs);
            }
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::{
        analysis::ty::effects::rows::{RowComponentRequirement, RowPath},
        test_db::{HirAnalysisTestDb, find_func},
    };

    #[test]
    fn const_effects_agree_with_profile() {
        for (clause, expected) in [
            ("Assets", EvalProfile::Assets),
            ("Reflect", EvalProfile::Reflect),
            ("Reflect, ct: CompileTime", EvalProfile::ReflectAndAssets),
            ("Assets, bad: u8", EvalProfile::PureType),
            ("Reflect, bad: u8", EvalProfile::PureType),
            ("Reflect, ct: mut CompileTime", EvalProfile::PureType),
        ] {
            let valid = expected != EvalProfile::PureType;
            let mut db = HirAnalysisTestDb::default();
            let source = format!(
                "use core::asset::Assets\nuse core::reflect::{{Reflect, CompileTime}}\nconst N: usize uses ({clause}) = 0\n"
            );
            let file = db.new_stand_alone("const_profile.fe".into(), &source);
            let (module, _) = db.top_mod(file);
            let item = module
                .children_non_nested(&db)
                .find_map(|item| match item {
                    ItemKind::Const(c) => Some(c),
                    _ => None,
                })
                .unwrap();
            let owner = BodyOwner::Const(item);
            assert_eq!(
                crate::analysis::ty::ty_check::check_const_body(&db, item)
                    .0
                    .is_empty(),
                valid,
                "{clause}"
            );
            assert_eq!(
                requested_eval_profile_for_owner(&db, owner),
                expected,
                "{clause}"
            );
            if valid {
                db.assert_no_diags(module);
            }
        }
    }

    #[test]
    fn const_effects_distinguish_empty_failed_and_dependent_nested_rows() {
        let mut db = HirAnalysisTestDb::default();
        let file = db.new_stand_alone(
            "const_rows.fe".into(),
            "const fn consume<F: Fn(u256) -> u256>() uses F::E {}",
        );
        let (module, _) = db.top_mod(file);
        let func = find_func(&db, module, "consume");
        let mut requirement = const_fn_requirements(&db, func, None)
            .unwrap()
            .pop()
            .unwrap();
        let row = requirement.key.key_row().unwrap();
        let mut expansion = RowExpansion::default();
        assert!(matches!(
            classify_expanded_effects(&db, &expansion, false),
            InstanceEffects::Pure
        ));
        expansion.instantiation_failed = true;
        assert!(matches!(
            classify_expanded_effects(&db, &expansion, false),
            InstanceEffects::Unsupported
        ));
        expansion.instantiation_failed = false;
        expansion.abstract_rows.push((requirement.binding_idx, row));
        let InstanceEffects::Blocked(direct) = classify_expanded_effects(&db, &expansion, false)
        else {
            panic!("expected the direct row to block on the generic parameter");
        };
        expansion.abstract_rows.clear();
        let path = RowPath::entry(requirement.binding_idx);
        expansion.components.push(RowComponentRequirement {
            path: path.clone(),
            requirement: requirement.clone(),
        });
        assert!(
            matches!(classify_expanded_effects(&db, &expansion, false), InstanceEffects::Blocked(nested) if direct == nested)
        );
        let mut immutable = requirement.clone();
        immutable.key = EffectRequirementKey::Trait(row.inst);
        expansion.components[0].requirement = immutable;
        assert!(matches!(
            classify_expanded_effects(&db, &expansion, false),
            InstanceEffects::MemoryProviders
        ));
        let mut mutable_type = requirement.clone();
        mutable_type.is_mut = true;
        mutable_type.key = EffectRequirementKey::Type(TyId::u256(&db));
        expansion.components[0].requirement = mutable_type;
        assert!(matches!(
            classify_expanded_effects(&db, &expansion, false),
            InstanceEffects::MemoryProviders
        ));
        expansion.components[0].requirement = requirement.clone();
        requirement.key = EffectRequirementKey::Other;
        expansion
            .components
            .push(RowComponentRequirement { path, requirement });
        assert!(matches!(
            classify_expanded_effects(&db, &expansion, false),
            InstanceEffects::Unsupported
        ));
    }
}
