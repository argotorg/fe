use crate::{
    analysis::place::{
        Place, PlaceBase, PlaceProjection, is_grant_place_expr, is_pointer_place_expr,
    },
    hir_def::{
        BinOp, Body, Const, Contract, Expr, ExprId, Func, IdentId, ItemKind, Mod, ModeMarker,
        Partial, Pat, PatId, Stmt, StmtId, TypeId as HirTypeId, scope_graph::ScopeId,
    },
    span::DynLazySpan,
};

use crate::hir_def::CallableDef;
use crate::hir_def::params::{FuncParam, FuncParamMode};
use common::indexmap::{IndexMap, IndexSet};
use cranelift_entity::{PrimaryMap, SecondaryMap};
use num_bigint::BigInt;
use rustc_hash::{FxHashMap, FxHashSet};
use salsa::SalsaValue;
use std::collections::BTreeMap;
use thin_vec::ThinVec;

use super::effect_env as keyed_effect_env;
use super::owner::BodyOwner;
use super::{
    BodyPathSite, BuiltinOp, Callable, ConstIntrinsicKind, ConstRef, PathFormedTypes,
    SemanticExprLowering, SumShapeOp, TyChecker, TypedBody, TypedBodyTables, ValuePathRef,
    callable::EffectProviderSpecialization, const_requirements::PathRequirements,
    stmt::ForLoopPlan, written_type_bounds,
};
use crate::analysis::ty::pattern_ir::{
    PatternAnalysisStatus, PatternStore, ValidatedPat, ValidatedPatId,
};
use crate::analysis::{
    HirAnalysisDb,
    semantic::consts::int_const,
    ty::{
        closure::closure_effect_requirements,
        const_ty::{
            CallableInputOrigin, ConstTyData, const_body_assumptions, const_ty_from_sem_const,
        },
        corelib::resolve_lib_type_path,
        drop_glue::implements_drop,
        effects::{
            EffectForwarder, EffectKeyKind,
            elaborate::{build_pattern_from_requirement_decl, seed_forwarder_from_requirement},
            model::EffectRequirementDecl,
            rows::{RowComponent, RowComponentRequirement, expand_rows},
        },
        evidence::prove_reporting,
        fold::{TyFoldable, TyFolder},
        normalize::normalize_ty,
        provider::AddressSpace,
        shape::{Shape, SumKind},
        trait_def::TraitInstId,
        trait_resolution::{
            PredicateListId, TraitSolveCx, constraint::collect_func_effect_provider_constraints,
        },
        ty_def::{
            BorrowKind, ClosureCallKind, ClosureDef, ClosureTy, InvalidCause, Kind, StringFallback,
            TyData, TyFlags, TyId, TyVarSort,
        },
        ty_lower::lower_hir_ty,
        unify::UnificationTable,
    },
};
use crate::core::semantic::{
    EffectEnvView, EffectRequirement, EffectRequirementKey, ProviderBinding,
    ResolvedEffectBindingInfo, row_effect_provider,
};

/// The assumptions `func`'s body is checked under at `mode`, before a
/// closure in the body adds its own: its declared bounds
/// (`func_declared_bounds`) extended with what they imply.
pub(crate) fn func_signature<'db>(
    db: &'db dyn HirAnalysisDb,
    func: Func<'db>,
    mode: Option<BorrowKind>,
) -> PredicateListId<'db> {
    func_declared_bounds(db, func, mode).extend_all_bounds(db)
}

/// The bounds `func`'s body declares at `mode`: its own and its parent's,
/// with a trait method's `Self: Trait`, and those its trait-keyed effects and
/// their rows' components put on their providers. A call proves these for
/// the instance of `func` it makes; the instance proves what they imply.
#[salsa::tracked(returns(copy))]
pub(crate) fn func_declared_bounds<'db>(
    db: &'db dyn HirAnalysisDb,
    func: Func<'db>,
    mode: Option<BorrowKind>,
) -> PredicateListId<'db> {
    let base = crate::semantic::func_body_assumptions(db, func).at_mode(db, mode);
    let mut preds = base.list(db).to_vec();
    preds.extend(collect_func_effect_provider_constraints(db, func));
    if let Some(body) = func.body(db) {
        preds.extend(
            func_row_components(db, func, mode)
                .iter()
                .filter_map(|component| {
                    let trait_inst = component.requirement.key.key_trait()?;
                    let provider =
                        row_effect_provider(db, body.scope(), None, &component.requirement);
                    Some(super::super::instantiate_trait_self(
                        db,
                        trait_inst,
                        provider.provider_ty,
                    ))
                }),
        );
    }
    PredicateListId::new(db, preds)
}

/// The components of `func`'s rows its body binds at `mode`, numbered after
/// its declared effects. A row that stays abstract may expand in an instance
/// and renumber the components after it, so components are only bound when
/// every row expands.
#[salsa::tracked(returns(ref))]
pub(crate) fn func_row_components<'db>(
    db: &'db dyn HirAnalysisDb,
    func: Func<'db>,
    mode: Option<BorrowKind>,
) -> Vec<RowComponentRequirement<'db>> {
    let rows = expand_rows(
        db,
        func.effect_requirements(db, mode),
        func.scope(),
        crate::semantic::func_body_assumptions(db, func)
            .at_mode(db, mode)
            .extend_all_bounds(db),
    );
    if rows.abstract_rows.is_empty()
        && rows
            .components
            .iter()
            .all(|component| component.requirement.key.key_row().is_none())
    {
        rows.components
    } else {
        Vec::new()
    }
}

pub(crate) struct TyCheckEnv<'db> {
    pub(super) pending_dependency: Option<String>,
    db: &'db dyn HirAnalysisDb,
    owner: BodyOwner<'db>,
    owner_scope: ScopeId<'db>,
    body: Body<'db>,

    pat_ty: SecondaryMap<PatId, Option<TyId<'db>>>,
    expr_ty: SecondaryMap<ExprId, Option<ExprProp<'db>>>,
    rejected_exprs: FxHashSet<ExprId>,
    rejected_stmts: FxHashSet<StmtId>,
    const_refs: SecondaryMap<ExprId, Option<ConstRef<'db>>>,
    value_path_refs: SecondaryMap<ExprId, Option<ValuePathRef<'db>>>,
    type_construct_lowerings: BTreeMap<ExprId, super::TypeConstructLowering<'db>>,
    callables: SecondaryMap<ExprId, Option<Callable<'db>>>,
    semantic_expr_lowering: BTreeMap<ExprId, SemanticExprLowering<'db>>,
    record_init_lowering: SecondaryMap<ExprId, Option<super::RecordInitLowering<'db>>>,
    closure_infos: SecondaryMap<ExprId, Option<ClosureInfo<'db>>>,
    resolved_field_index: SecondaryMap<ExprId, Option<u16>>,

    deferred: Vec<DeferredTask<'db>>,

    effect_env: keyed_effect_env::EffectEnv<'db>,
    effect_bounds: ThinVec<TraitInstId<'db>>,
    base_assumptions: PredicateListId<'db>,
    /// The assumptions the body's owner declares, before a closure in the
    /// body adds its own: what an instance receives proofs of.
    signature: PredicateListId<'db>,
    assumptions: PredicateListId<'db>,
    var_env: Vec<BlockEnv<'db>>,
    /// The index of the block each binding is registered in, which tells
    /// whether a closure body's use of it is a capture.
    binding_block_idx: FxHashMap<LocalBinding<'db>, usize>,
    /// The closures whose bodies are being checked, innermost last.
    closure_stack: Vec<ActiveClosure<'db>>,
    /// One lexical parent and one capture record per unfinished closure.
    /// Leaving the lexical scope does not change how a capture is recorded.
    capture_states: FxHashMap<ExprId, CaptureState<'db>>,
    pub(super) finalized_closures: FxHashMap<ClosureDef<'db>, ClosureTy<'db>>,
    closure_expectations: FxHashMap<ExprId, ClosureExpectation<'db>>,
    /// Accesses closures capture whose types were not yet known, with the
    /// path that captures each, to check once types are known.
    access_captures: Vec<(ExprId, LocalBinding<'db>, TyId<'db>)>,
    /// The rows of the closures checked so far.
    closure_effects: FxHashMap<ExprId, Vec<ResolvedEffectBindingInfo<'db>>>,
    /// The effect environments of the closures checked so far, where their
    /// deferred calls resolve.
    closure_envs: FxHashMap<ExprId, keyed_effect_env::EffectEnv<'db>>,
    /// The checked closure a deferred call being resolved is in, with the
    /// environment its own replaced.
    late_closure: Option<(ClosureDef<'db>, keyed_effect_env::EffectEnv<'db>)>,
    /// The closure whose unfinished dispatch is being resumed. Nested
    /// calls that must wait inherit its outstanding work.
    dispatch_owner: Option<ExprId>,
    /// The components of the rows a function's effects name, when its view
    /// expands every row: the body uses them as its own effects.
    row_components: Vec<ResolvedEffectBindingInfo<'db>>,
    pending_vars: FxHashMap<IdentId<'db>, LocalBinding<'db>>,
    expr_stack: Vec<ExprId>,

    /// Param bindings for transfer to TypedBody
    param_bindings: Vec<LocalBinding<'db>>,
    /// The inputs a call passes the body: each parameter, or each part of a
    /// product parameter.
    input_bindings: Vec<LocalBinding<'db>>,
    /// The shapes of the product parameters, by index.
    param_products: Vec<(ParamSite<'db>, usize, Shape<'db>)>,
    /// The opaque parts of products that destructured parameters bind whole,
    /// by the name's pattern.
    transport_parts: Vec<(PatId, Shape<'db>)>,
    /// Pat bindings for transfer to TypedBody
    pat_bindings: SecondaryMap<PatId, Option<LocalBinding<'db>>>,
    local_borrow_providers: SecondaryMap<PatId, Option<AddressSpace>>,
    /// Binding capture mode for local variables (keyed by the pattern that introduces them)
    pat_binding_modes: SecondaryMap<PatId, Option<PatBindingMode>>,
    pattern_store: PatternStore<'db>,
    pattern_status: SecondaryMap<PatId, PatternAnalysisStatus>,

    /// Resolved effect arguments at call sites, keyed by the call expression.
    call_effect_args: SecondaryMap<ExprId, Option<Vec<super::ResolvedEffectArg<'db>>>>,

    /// Expressions granting accesses that were used as accesses: bound by a
    /// pattern, passed to a view or `mut` parameter, used as a receiver or
    /// place base, or yielded. Any other use of `ref p`, `mut p` or a tuple or
    /// sum shape is a value use, which is an error.
    consumed_accesses: FxHashSet<ExprId>,
    /// The places a pattern is matched against, which bind each component
    /// where it lies.
    /// How typed operations use the place they take from a closure.
    place_uses: FxHashMap<ExprId, PlaceUse<'db>>,
    matched_places: FxHashSet<ExprId>,
    /// The matched places whose patterns have no `ref` or `mut` binding.
    inspected_places: FxHashSet<ExprId>,
    /// Index expressions naming an entry of a collection whose elements are
    /// places (`core::ops::StateIndex`).
    place_entries: FxHashSet<ExprId>,
    /// The expressions of type `!` typed as their context's type.
    never_coercions: FxHashSet<ExprId>,
    /// The tuples that are unsafe splits (`check_unsafe_split`).
    unsafe_splits: FxHashSet<ExprId>,
    /// The tuples passed to product parameters, a part each.
    product_args: FxHashSet<ExprId>,
    /// The calls `f(..)` of callable values, whose callee is the receiver.
    value_calls: FxHashSet<ExprId>,
    /// The operators on primitive operands, by their built-in operation.
    builtin_ops: FxHashMap<ExprId, BuiltinOp>,
    /// The compound assignments that assign their operator method's result
    /// (`x = x.wrapping_add(y)`) rather than call an `*Assign` method.
    operator_assigns: FxHashSet<ExprId>,
    covered_providers: FxHashSet<ExprId>,
    try_plans: SecondaryMap<ExprId, Option<super::TryPlan>>,
    /// The part of a projection's return shape each yield site grants.
    yield_shapes: SecondaryMap<ExprId, Option<Shape<'db>>>,

    /// The Collection protocol plan of each for loop, keyed by its statement.
    for_loop_plans: SecondaryMap<StmtId, Option<ForLoopPlan<'db>>>,

    /// The constrained type applications that resolving the body's paths
    /// passed through, each with the span of the expression or pattern whose
    /// path it is.
    path_applications: Vec<(DynLazySpan<'db>, TyId<'db>)>,
    path_formed_types: FxHashMap<BodyPathSite<'db>, PathFormedTypes<'db>>,
    pub(super) const_dependencies: Vec<TyId<'db>>,

    /// The bounds of the alias parameters that resolving the body's paths
    /// passed through, on their arguments, each with the span of the
    /// expression or pattern whose path it is. They are checked once
    /// inference has found the arguments it supplies.
    path_bounds: Vec<(DynLazySpan<'db>, TraitInstId<'db>)>,
}

/// A closure expression's parameters and captured bindings, in the order of
/// its type's environment fields.
#[derive(Debug, Clone, PartialEq, Eq, Hash, SalsaValue)]
pub struct ClosureInfo<'db> {
    pub params: Vec<LocalBinding<'db>>,
    pub captures: Vec<ClosureCapture<'db>>,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash, SalsaValue)]
pub struct ClosureCapture<'db> {
    pub binding: LocalBinding<'db>,
    pub ty: TyId<'db>,
}

/// A site and the type of the value it takes from the environment.
type CaptureValues<'db> = IndexSet<(ExprId, TyId<'db>)>;

#[derive(Clone, Copy)]
pub(super) enum PlaceUse<'db> {
    Borrow,
    Read(TyId<'db>),
}

struct CaptureUse {
    expr: ExprId,
    /// Immediate projection and tuple parents, then the first consumer.
    parents: Vec<ExprId>,
}

pub(super) struct PendingCaptureUse<'db> {
    pub site: ExprId,
    pub ty: TyId<'db>,
    pub call: ExprId,
    pub argument: usize,
    pub tuple_path: Vec<usize>,
}

/// An ordinary tuple value materializes its elements, even if the call
/// subsequently views that tuple. Only a product parameter's tuple shape
/// supplies separate operand modes for its elements.
pub(super) fn operand_shape<'db>(
    mut shape: &Shape<'db>,
    tuple_path: &[usize],
    actual_ty: TyId<'db>,
) -> Shape<'db> {
    for &index in tuple_path {
        let Shape::Tuple(parts) = shape else {
            return Shape::Owned(actual_ty);
        };
        let Some(part) = parts.get(index) else {
            return Shape::Owned(actual_ty);
        };
        shape = part;
    }
    shape.clone()
}

struct ActiveClosure<'db> {
    def: ClosureDef<'db>,
    /// The enclosing body's effect environment, which the closure's body
    /// does not see: what it uses of it are the closure's row's components.
    enclosing_effects: keyed_effect_env::EffectEnv<'db>,
    enclosing_late_closure: Option<(ClosureDef<'db>, keyed_effect_env::EffectEnv<'db>)>,
    params: Vec<LocalBinding<'db>>,
}

/// The same capture state follows a closure from lexical checking through
/// the last call whose arguments or effects depend on method selection.
#[derive(Default)]
struct CaptureState<'db> {
    parent: Option<ExprId>,
    /// Set at lexical exit if dispatch can still extend the environment.
    initial: Option<ClosureTy<'db>>,
    boundary_block_idx: usize,
    pending_dispatches: usize,
    deferred: Vec<(ExprId, TyId<'db>, TyId<'db>)>,
    captures: IndexMap<LocalBinding<'db>, TyId<'db>>,
    capture_uses: Vec<CaptureUse>,
    /// Components bound by value and whole bindings taken by nested closures.
    capture_values: CaptureValues<'db>,
}

impl<'db> ClosureTy<'db> {
    fn with_environment(
        self,
        db: &'db dyn HirAnalysisDb,
        captures: Vec<TyId<'db>>,
        kind: ClosureCallKind<'db>,
        effects: Vec<RowComponent<'db>>,
    ) -> Self {
        Self::new(
            db,
            self.def(db),
            self.parent_args(db).clone(),
            captures,
            kind,
            self.params(db).clone(),
            self.ret_ty(db),
            effects,
        )
    }
}

/// The callable shape a closure literal is expected to implement, from the
/// bound on the parameter it is passed to, deduced before its body is
/// checked.
#[derive(Debug, Clone)]
pub(super) struct ClosureExpectation<'db> {
    /// The shape of each parameter.
    pub(super) params: Vec<Shape<'db>>,
    pub(super) ret: Option<TyId<'db>>,
}

impl<'db> TyCheckEnv<'db> {
    pub(super) fn defer_for(
        &mut self,
        reason: crate::analysis::ty::trait_resolution::PendingReason,
    ) {
        self.pending_dependency
            .get_or_insert_with(|| reason.message().into());
    }

    pub(super) fn new(db: &'db dyn HirAnalysisDb, owner: BodyOwner<'db>) -> Result<Self, ()> {
        let Some(body) = owner.body(db) else {
            return Err(());
        };

        let owner_scope = owner.scope();

        // Compute base assumptions (without effect-derived bounds) up-front
        let (base_preds, base_assumptions) = match owner {
            BodyOwner::Func(func, mode) => {
                // Trait methods implicitly assume `Self: Trait` in their bodies so
                // default method calls resolve against the trait being implemented.
                // A `mut?` bound is the body's mode's.
                let preds = crate::semantic::func_body_assumptions(db, func).at_mode(db, mode);
                let assumptions = preds.extend_all_bounds(db);
                (preds, assumptions)
            }
            BodyOwner::AnonConstBody { .. }
            | BodyOwner::Const(_)
            | BodyOwner::ModGenerate { .. } => {
                let preds = const_body_assumptions(db, owner_scope);
                let assumptions = preds.extend_all_bounds(db);
                (preds, assumptions)
            }
            _ => {
                let empty = PredicateListId::empty_list(db);
                (empty, empty)
            }
        };

        let mut env = Self {
            db,
            owner,
            owner_scope,
            body,
            pat_ty: SecondaryMap::new(),
            expr_ty: SecondaryMap::new(),
            pending_dependency: None,
            rejected_exprs: FxHashSet::default(),
            rejected_stmts: FxHashSet::default(),
            const_refs: SecondaryMap::new(),
            value_path_refs: SecondaryMap::new(),
            type_construct_lowerings: BTreeMap::new(),
            callables: SecondaryMap::new(),
            semantic_expr_lowering: BTreeMap::new(),
            record_init_lowering: SecondaryMap::new(),
            closure_infos: SecondaryMap::new(),
            resolved_field_index: SecondaryMap::new(),
            deferred: Vec::new(),
            effect_env: keyed_effect_env::EffectEnv::new(),
            effect_bounds: ThinVec::new(),
            base_assumptions,
            signature: base_assumptions,
            assumptions: base_assumptions,
            var_env: vec![BlockEnv::new(owner_scope, 0, true)],
            binding_block_idx: FxHashMap::default(),
            closure_stack: Vec::new(),
            capture_states: FxHashMap::default(),
            finalized_closures: FxHashMap::default(),
            closure_expectations: FxHashMap::default(),
            access_captures: Vec::new(),
            closure_effects: FxHashMap::default(),
            closure_envs: FxHashMap::default(),
            late_closure: None,
            dispatch_owner: None,
            row_components: Vec::new(),
            pending_vars: FxHashMap::default(),
            expr_stack: Vec::new(),
            param_bindings: Vec::new(),
            input_bindings: Vec::new(),
            param_products: Vec::new(),
            transport_parts: Vec::new(),
            pat_bindings: SecondaryMap::new(),
            local_borrow_providers: SecondaryMap::new(),
            pat_binding_modes: SecondaryMap::new(),
            pattern_store: PatternStore::default(),
            pattern_status: SecondaryMap::with_default(PatternAnalysisStatus::Invalid),
            call_effect_args: SecondaryMap::new(),
            consumed_accesses: FxHashSet::default(),
            place_uses: FxHashMap::default(),
            matched_places: FxHashSet::default(),
            inspected_places: FxHashSet::default(),
            place_entries: FxHashSet::default(),
            never_coercions: FxHashSet::default(),
            unsafe_splits: FxHashSet::default(),
            product_args: FxHashSet::default(),
            value_calls: FxHashSet::default(),
            builtin_ops: FxHashMap::default(),
            operator_assigns: FxHashSet::default(),
            covered_providers: FxHashSet::default(),
            try_plans: SecondaryMap::new(),
            yield_shapes: SecondaryMap::new(),
            for_loop_plans: SecondaryMap::new(),
            path_applications: Vec::new(),
            path_formed_types: FxHashMap::default(),
            path_bounds: Vec::new(),
            const_dependencies: Vec::new(),
        };

        env.enter_scope(body.expr(db));

        match owner {
            BodyOwner::Func(func, mode) => {
                let bindings = func_param_bindings(db, func, mode);
                for (view, &var) in func.params(db).zip(&bindings.params) {
                    if let Some(name) = view.hir(db).and_then(FuncParam::binding_name) {
                        env.register_var_in_current_scope(name, var);
                    };
                }
                env.param_bindings = bindings.params;
                env.input_bindings = bindings.inputs;
                env.param_products = bindings.products;
            }
            BodyOwner::Const(_)
            | BodyOwner::ModGenerate { .. }
            | BodyOwner::AnonConstBody { .. } => {}
            BodyOwner::ContractInit { contract } => {
                let Some(init) = contract.init(db) else {
                    return Ok(env);
                };
                let assumptions = base_assumptions;
                for (idx, param) in init.params(db).data(db).iter().enumerate() {
                    let mut ty = match param
                        .ty
                        .to_opt()
                        .and_then(|ty| ty.without_mode(db).to_opt())
                    {
                        Some(hir_ty) => lower_hir_ty(db, hir_ty, owner_scope, assumptions),
                        None => TyId::invalid(db, InvalidCause::ParseError),
                    };

                    if !ty.is_star_kind(db) {
                        ty = TyId::invalid(db, InvalidCause::Other);
                    }

                    let var = LocalBinding::Param {
                        site: ParamSite::ContractInit(contract),
                        idx,
                        mode: param.mode,
                        ty,
                        is_mut: param.is_mut,
                    };
                    env.param_bindings.push(var);
                    env.input_bindings.push(var);
                    if let Some(name) = param.binding_name() {
                        env.register_var_in_current_scope(name, var);
                    }
                }
            }
            BodyOwner::ContractRecvArm { .. } | BodyOwner::Closure { .. } => {}
        }

        env.register_effect_bindings(base_assumptions);

        // Finalize assumptions by merging in effect-derived bounds
        env.assumptions = if let BodyOwner::Func(func, mode) = owner {
            func_signature(db, func, mode)
        } else {
            let mut preds = base_preds.list(db).to_vec();
            preds.extend(env.effect_bounds.iter().copied());
            PredicateListId::new(db, preds).extend_all_bounds(db)
        };
        env.signature = env.assumptions;

        Ok(env)
    }

    fn register_effect_bindings(&mut self, base_assumptions: PredicateListId<'db>) {
        match self.owner {
            BodyOwner::Func(func, mode) => self.register_func_effect_bindings(func, mode),
            BodyOwner::Const(const_) => self.register_const_effect_bindings(const_),
            BodyOwner::AnonConstBody { body, .. } => {
                if let Some(ItemKind::Const(const_)) = body.scope().parent_item(self.db)
                    && const_.body(self.db).to_opt() == Some(body)
                {
                    self.register_const_effect_bindings(const_);
                }
            }
            BodyOwner::ModGenerate { .. } | BodyOwner::Closure { .. } => {}
            BodyOwner::ContractInit { .. } => {
                self.register_contract_effect_bindings(base_assumptions)
            }
            BodyOwner::ContractRecvArm { .. } => {
                self.register_contract_effect_bindings(base_assumptions)
            }
        }
    }

    fn register_const_effect_bindings(&mut self, const_: Const<'db>) {
        // Bind written witnesses even during error recovery. Only resolve_const_effects
        // decides whether the declaration grants evaluation capabilities.
        let site = EffectParamSite::Const(const_);
        for binding in crate::core::semantic::effect_requirements_for_site(self.db, site) {
            if !matches!(
                binding.key.kind(),
                EffectKeyKind::Type | EffectKeyKind::Trait
            ) {
                continue;
            }
            let idx = binding.binding_idx as usize;
            let Some(resolved_binding) = self.resolved_effect_binding(site, idx) else {
                continue;
            };
            self.register_var_in_current_scope(
                resolved_binding.requirement.binding_name,
                LocalBinding::effect_param(&resolved_binding),
            );
        }
    }

    fn register_func_effect_bindings(&mut self, func: Func<'db>, mode: Option<BorrowKind>) {
        for binding in func.effect_requirements(self.db, mode) {
            if !matches!(
                binding.key.kind(),
                EffectKeyKind::Type | EffectKeyKind::Trait
            ) {
                continue;
            }
            let idx = binding.binding_idx as usize;
            let Some(resolved_binding) =
                self.resolved_effect_binding(EffectParamSite::Func(func, mode), idx)
            else {
                continue;
            };
            self.register_var_in_current_scope(
                resolved_binding.requirement.binding_name,
                LocalBinding::effect_param(&resolved_binding),
            );
        }
        for component in func_row_components(self.db, func, mode) {
            let requirement = component.requirement.clone();
            let provider = row_effect_provider(self.db, self.body.scope(), None, &requirement);
            self.row_components.push(ResolvedEffectBindingInfo {
                requirement,
                provider,
            });
        }
    }

    /// The row component of the function body at `site` numbered `idx`.
    fn row_component(
        &self,
        site: EffectParamSite<'db>,
        idx: usize,
    ) -> Option<&ResolvedEffectBindingInfo<'db>> {
        self.row_components.iter().find(|component| {
            component.requirement.binding_site == site
                && component.requirement.binding_idx as usize == idx
        })
    }

    pub(super) fn row_components(&self) -> &[ResolvedEffectBindingInfo<'db>] {
        &self.row_components
    }

    fn contract_effect_site(&self) -> Option<(Contract<'db>, EffectParamSite<'db>)> {
        match self.owner {
            BodyOwner::ContractInit { contract } => {
                Some((contract, EffectParamSite::ContractInit { contract }))
            }
            BodyOwner::ContractRecvArm {
                contract,
                recv_idx,
                arm_idx,
                ..
            } => Some((
                contract,
                EffectParamSite::ContractRecvArm {
                    contract,
                    recv_idx,
                    arm_idx,
                },
            )),
            BodyOwner::Func(_, _)
            | BodyOwner::Const(_)
            | BodyOwner::ModGenerate { .. }
            | BodyOwner::AnonConstBody { .. }
            | BodyOwner::Closure { .. } => None,
        }
    }

    fn contract_effect_env_view(&self) -> Option<(Contract<'db>, EffectEnvView<'db>)> {
        self.contract_effect_site()
            .map(|(contract, site)| (contract, EffectEnvView::new(site)))
    }

    pub(super) fn semantic_effect_requirement(
        &self,
        site: EffectParamSite<'db>,
        idx: usize,
    ) -> Option<EffectRequirement<'db>> {
        self.resolved_effect_binding(site, idx)
            .map(|binding| binding.requirement)
    }

    pub(super) fn resolved_effect_binding(
        &self,
        site: EffectParamSite<'db>,
        idx: usize,
    ) -> Option<ResolvedEffectBindingInfo<'db>> {
        // A closure's row is the body's own, still being checked.
        if let EffectParamSite::Closure(def) = site {
            return self.closure_effects.get(&def.expr)?.get(idx).cloned();
        }
        if let Some(component) = self.row_component(site, idx) {
            return Some(component.clone());
        }
        EffectEnvView::new(site).resolved_binding(self.db, idx)
    }

    pub(super) fn provider_binding(
        &self,
        site: EffectParamSite<'db>,
        provider_idx: u32,
    ) -> Option<ProviderBinding<'db>> {
        EffectEnvView::new(site)
            .providers(self.db)
            .into_iter()
            .find(|provider| provider.provider_idx == provider_idx)
    }

    pub(super) fn resolved_provider_binding(
        &self,
        site: EffectParamSite<'db>,
        idx: usize,
    ) -> Option<ProviderBinding<'db>> {
        self.resolved_effect_binding(site, idx)
            .map(|binding| binding.provider)
    }

    fn effect_binding_scope(&self, site: EffectParamSite<'db>) -> ScopeId<'db> {
        match site {
            EffectParamSite::Func(func, _) => func.scope(),
            EffectParamSite::Const(const_) => const_.scope(),
            EffectParamSite::ModGenerate(mod_) => {
                mod_.scope().parent(self.db).unwrap_or_else(|| mod_.scope())
            }
            EffectParamSite::Contract(contract)
            | EffectParamSite::ContractInit { contract }
            | EffectParamSite::ContractRecvArm { contract, .. } => contract.scope(),
            EffectParamSite::Closure(def) => def.body.scope(),
        }
    }

    fn resolved_effect_param_ty(
        &self,
        site: EffectParamSite<'db>,
        idx: usize,
    ) -> Option<TyId<'db>> {
        if let EffectParamSite::Closure(_) = site {
            return self
                .resolved_effect_binding(site, idx)?
                .requirement
                .key
                .binding_ty(self.db);
        }
        if let Some(component) = self.row_component(site, idx) {
            return match component.requirement.key {
                EffectRequirementKey::Trait(_) => Some(component.provider.provider_ty),
                _ => component.requirement.key.binding_ty(self.db),
            };
        }
        EffectEnvView::new(site).visible_effect_binding_ty(self.db, idx)
    }

    fn register_contract_effect_bindings(&mut self, _base_assumptions: PredicateListId<'db>) {
        let Some((_contract, view)) = self.contract_effect_env_view() else {
            return;
        };
        for binding in view.requirements(self.db) {
            if !matches!(
                binding.key.kind(),
                EffectKeyKind::Type | EffectKeyKind::Trait
            ) {
                continue;
            }

            if let (Some(provider), Some(trait_inst)) = (
                self.resolved_provider_binding(binding.binding_site, binding.binding_idx as usize),
                binding.key.key_trait(),
            ) {
                self.effect_bounds
                    .push(super::super::instantiate_trait_self(
                        self.db,
                        trait_inst,
                        provider.provider_ty,
                    ));
            }

            let idx = binding.binding_idx as usize;
            let Some(resolved_binding) = self.resolved_effect_binding(binding.binding_site, idx)
            else {
                continue;
            };
            self.register_var_in_current_scope(
                resolved_binding.requirement.binding_name,
                LocalBinding::effect_param(&resolved_binding),
            );
        }
    }

    fn effect_site_quote_frame(&self, site: EffectParamSite<'db>) -> Option<usize> {
        match site {
            EffectParamSite::Func(func, _) => func.scope().data(self.db).quote_frame_id,
            EffectParamSite::Const(const_) => const_.scope().data(self.db).quote_frame_id,
            EffectParamSite::ModGenerate(mod_) => mod_.scope().data(self.db).quote_frame_id,
            EffectParamSite::Contract(contract)
            | EffectParamSite::ContractInit { contract }
            | EffectParamSite::ContractRecvArm { contract, .. } => {
                contract.scope().data(self.db).quote_frame_id
            }
            EffectParamSite::Closure(def) => def
                .body
                .expr_quote_origin(self.db, def.expr)
                .map(|o| o.frame_id)
                .or_else(|| def.body.scope().data(self.db).quote_frame_id),
        }
    }

    pub(super) fn param_site_quote_frame(&self, site: ParamSite<'db>) -> Option<usize> {
        match site {
            ParamSite::Func(func) => func.scope().data(self.db).quote_frame_id,
            ParamSite::ContractInit(contract) => contract.scope().data(self.db).quote_frame_id,
            ParamSite::Closure(def) | ParamSite::ClosureEnv(def) => def
                .body
                .expr_quote_origin(self.db, def.expr)
                .map(|o| o.frame_id)
                .or_else(|| def.body.scope().data(self.db).quote_frame_id),
            ParamSite::EffectField(effect_site) => self.effect_site_quote_frame(effect_site),
        }
    }

    fn binding_quote_frame(&self, binding: LocalBinding<'db>) -> Option<usize> {
        match binding {
            LocalBinding::Local { pat, .. } => {
                if let Partial::Present(Pat::Path(Partial::Present(pat_path), _)) =
                    pat.data(self.db, self.body)
                {
                    pat_path.local_quote_origin(self.db).map(|o| o.frame_id)
                } else {
                    None
                }
            }
            LocalBinding::Param { site, idx, .. } => {
                if param_name(self.db, site, idx).is_some_and(|n| n.data(self.db) == "self") {
                    None
                } else {
                    self.param_site_quote_frame(site)
                }
            }
            LocalBinding::ParamPart { site, .. } => self.param_site_quote_frame(site),
            LocalBinding::EffectParam { site, .. } => self.effect_site_quote_frame(site),
        }
    }

    fn register_var_in_current_scope(&mut self, name: IdentId<'db>, binding: LocalBinding<'db>) {
        let block_idx = self.current_block_idx();
        let frame_id = self.binding_quote_frame(binding);
        self.var_env
            .last_mut()
            .expect("scope exists")
            .register_var(name, frame_id, binding);
        self.binding_block_idx.insert(binding, block_idx);
    }

    pub(super) fn typed_expr(&self, expr: ExprId) -> Option<ExprProp<'db>> {
        self.expr_ty[expr].clone()
    }

    pub(super) fn expr_place(&self, expr: ExprId) -> Option<Place<'db>> {
        Place::from_expr_in_body(
            self.db,
            self.body,
            expr,
            |expr| self.typed_expr(expr).and_then(|p| p.binding),
            |expr| self.typed_expr_ty(expr),
            |expr| self.place_entries.contains(&expr),
        )
    }

    /// Returns `true` if `expr` is an assignable, borrowable location: a
    /// binding-rooted place, memory addressed by a pointer, or a place in a
    /// projection's grant.
    pub(super) fn is_place_expr(&self, expr: ExprId) -> bool {
        self.expr_place(expr).is_some()
            || self.is_pointer_place_expr(expr)
            || self.is_grant_place(expr)
    }

    pub(super) fn is_grant_place(&self, expr: ExprId) -> bool {
        is_grant_place_expr(self.db, self.body, expr, &|expr| {
            self.typed_expr(expr)
                .is_some_and(|prop| prop.access().is_some())
        })
    }

    pub(super) fn is_pointer_place_expr(&self, expr: ExprId) -> bool {
        is_pointer_place_expr(self.db, self.body, expr, &mut |expr| {
            self.typed_expr_ty(expr)
        })
    }

    fn typed_expr_ty(&self, expr: ExprId) -> TyId<'db> {
        self.typed_expr(expr).map_or_else(
            || TyId::invalid(self.db, InvalidCause::Other),
            |prop| prop.ty,
        )
    }

    pub(super) fn register_callable(&mut self, expr: ExprId, callable: Callable<'db>) {
        if self.callables[expr].replace(callable).is_some() {
            panic!("callable is already registered for the given expr")
        }
    }

    pub(super) fn take_preview(&mut self, expr: ExprId) -> Callable<'db> {
        debug_assert!(!self.semantic_expr_lowering.contains_key(&expr));
        self.callables[expr]
            .take()
            .expect("a preview has a signature")
    }

    /// Calls the callee `expr` resolved to at `mode`.
    pub(super) fn set_call_mode(&mut self, expr: ExprId, mode: Option<BorrowKind>) {
        if let Some(callable) = &mut self.callables[expr] {
            callable.set_mode(mode);
        }
        if let Some(SemanticExprLowering::Call { callable }) =
            self.semantic_expr_lowering.get_mut(&expr)
        {
            callable.set_mode(mode);
        }
    }

    pub(super) fn register_const_ref(&mut self, expr: ExprId, const_ref: ConstRef<'db>) {
        if self.const_refs[expr].replace(const_ref).is_some() {
            panic!("const ref is already registered for the given expr")
        }
    }

    pub(super) fn value_path_ref(&self, expr: ExprId) -> Option<ValuePathRef<'db>> {
        self.value_path_refs[expr]
    }

    pub(super) fn register_value_path_ref(&mut self, expr: ExprId, value_path: ValuePathRef<'db>) {
        if self.value_path_refs[expr].replace(value_path).is_some() {
            panic!("value path ref is already registered for the given expr")
        }
    }

    pub(super) fn register_type_construct_lowering(
        &mut self,
        expr: ExprId,
        lowering: super::TypeConstructLowering<'db>,
    ) {
        self.type_construct_lowerings.insert(expr, lowering);
    }

    pub(super) fn register_path_requirements(
        &mut self,
        site_node: BodyPathSite<'db>,
        site: DynLazySpan<'db>,
        requirements: PathRequirements<'db>,
    ) {
        let PathRequirements {
            applications,
            bounds,
            formed_types,
        } = requirements;
        self.path_applications.extend(
            applications
                .into_iter()
                .map(|application| (site.clone(), application)),
        );
        self.path_bounds
            .extend(bounds.into_iter().map(|bound| (site.clone(), bound)));
        self.register_path_formed_types(site_node, formed_types);
    }

    pub(super) fn register_path_formed_types(
        &mut self,
        site_node: BodyPathSite<'db>,
        formed_types: Vec<TyId<'db>>,
    ) {
        if !formed_types.is_empty() {
            let scope = self.scope();
            self.path_formed_types
                .entry(site_node)
                .or_insert_with(|| PathFormedTypes {
                    scope,
                    types: Vec::new(),
                })
                .types
                .extend(formed_types);
        }
    }

    pub(super) fn take_path_formed_types(
        &mut self,
    ) -> FxHashMap<BodyPathSite<'db>, PathFormedTypes<'db>> {
        std::mem::take(&mut self.path_formed_types)
    }

    pub(super) fn take_path_bounds(&mut self) -> Vec<(DynLazySpan<'db>, TraitInstId<'db>)> {
        std::mem::take(&mut self.path_bounds)
    }

    pub(super) fn register_for_loop_plan(&mut self, stmt: StmtId, plan: ForLoopPlan<'db>) {
        if self.for_loop_plans[stmt].replace(plan).is_some() {
            panic!("for loop seq is already registered for the given stmt")
        }
    }

    pub(super) fn callable_expr(&self, expr: ExprId) -> Option<&Callable<'db>> {
        self.callables[expr].as_ref()
    }

    /// The `Option` or `Result` method `expr` calls on a sum shape.
    pub(super) fn sum_shape_op(&self, expr: ExprId) -> Option<SumShapeOp> {
        match self.semantic_expr_lowering.get(&expr) {
            Some(&SemanticExprLowering::SumShape { op, .. }) => Some(op),
            _ => None,
        }
    }

    pub(super) fn expr_const_ref(&self, expr: ExprId) -> Option<ConstRef<'db>> {
        self.const_refs[expr]
    }

    pub(super) fn register_semantic_expr_lowering(
        &mut self,
        expr: ExprId,
        lowering: SemanticExprLowering<'db>,
    ) {
        if self.semantic_expr_lowering.insert(expr, lowering).is_some() {
            panic!("semantic expr lowering is already registered for the given expr")
        }
    }

    pub(super) fn register_record_init_lowering(
        &mut self,
        expr: ExprId,
        lowering: super::RecordInitLowering<'db>,
    ) {
        if self.record_init_lowering[expr].replace(lowering).is_some() {
            panic!("record init lowering is already registered for the given expr")
        }
    }

    pub(super) fn register_resolved_field_index(&mut self, expr: ExprId, field_index: u16) {
        if self.resolved_field_index[expr]
            .replace(field_index)
            .is_some()
        {
            panic!("resolved field index is already registered for the given expr")
        }
    }

    pub(super) fn resolved_field_index(&self, expr: ExprId) -> Option<u16> {
        self.resolved_field_index[expr]
    }

    pub(super) fn register_semantic_call(&mut self, expr: ExprId, callable: Callable<'db>) {
        self.register_callable(expr, callable.clone());
        self.register_semantic_expr_lowering(expr, SemanticExprLowering::Call { callable });
    }

    pub(super) fn register_code_region_intrinsic(
        &mut self,
        expr: ExprId,
        callable: Callable<'db>,
        region_arg: ExprId,
        kind: super::CodeRegionIntrinsicKind,
    ) {
        self.register_callable(expr, callable.clone());
        self.register_semantic_expr_lowering(
            expr,
            SemanticExprLowering::CodeRegionIntrinsic {
                callable,
                region_arg,
                kind,
            },
        );
    }

    pub(super) fn register_const_intrinsic(
        &mut self,
        expr: ExprId,
        callable: Callable<'db>,
        kind: ConstIntrinsicKind,
    ) {
        self.register_callable(expr, callable.clone());
        self.register_semantic_expr_lowering(
            expr,
            SemanticExprLowering::ConstIntrinsic { callable, kind },
        );
    }

    pub(super) fn pattern_store(&self) -> &PatternStore<'db> {
        &self.pattern_store
    }

    /// Returns a callable if the body owner is a function.
    pub(super) fn func(&self) -> Option<CallableDef<'db>> {
        match self.owner {
            BodyOwner::Func(func, _) => func.as_callable(self.db),
            _ => None,
        }
    }

    pub(crate) fn assumptions(&self) -> PredicateListId<'db> {
        // Return the assumptions we computed in new, which includes
        // both generic bounds (if any) AND the effect parameter bounds.
        self.assumptions
    }

    pub(crate) fn base_assumptions(&self) -> PredicateListId<'db> {
        self.base_assumptions
    }

    pub(super) fn body(&self) -> Body<'db> {
        self.body
    }

    pub(super) fn owner(&self) -> BodyOwner<'db> {
        self.owner
    }

    pub(super) fn compute_expected_return(&self) -> TyId<'db> {
        match self.owner {
            BodyOwner::Func(func, _) => {
                let rt = func.return_ty(self.db);
                // A return reported where it is written checks nothing.
                if func.has_explicit_return_ty(self.db)
                    && (!rt.is_star_kind(self.db) || func.return_lacks_mode(self.db))
                {
                    TyId::invalid(self.db, InvalidCause::Other)
                } else {
                    rt
                }
            }
            BodyOwner::Const(const_) => {
                let ty = const_.ty(self.db);
                if ty.is_star_kind(self.db)
                    && !const_.hir_ty(self.db).is_some_and(|hir_ty| {
                        written_type_bounds(self.db, const_.into()).is_ill_formed(hir_ty)
                    })
                {
                    ty
                } else {
                    TyId::invalid(self.db, InvalidCause::Other)
                }
            }
            BodyOwner::ModGenerate { .. } => crate::core::meta::code_ty_for_kind(
                self.db,
                self.owner_scope,
                crate::core::meta::CodeKind::Item,
            )
            .unwrap_or_else(|| TyId::invalid(self.db, InvalidCause::Other)),
            BodyOwner::AnonConstBody { expected, .. } => {
                if expected.is_star_kind(self.db) {
                    expected
                } else {
                    TyId::invalid(self.db, InvalidCause::Other)
                }
            }
            BodyOwner::ContractInit { .. } => TyId::unit(self.db),
            BodyOwner::ContractRecvArm { .. } => {
                let Some(arm) = self.owner.recv_arm(self.db) else {
                    return TyId::invalid(self.db, InvalidCause::Other);
                };
                let Some(ret_ty) = arm.ret_ty else {
                    return TyId::unit(self.db);
                };

                let ty = lower_hir_ty(self.db, ret_ty, self.owner_scope, self.assumptions());
                if ty.is_star_kind(self.db) {
                    ty
                } else {
                    TyId::invalid(self.db, InvalidCause::Other)
                }
            }
            BodyOwner::Closure { ty, .. } => ty.ret_ty(self.db),
        }
    }

    pub(super) fn param_bindings(&self) -> &[LocalBinding<'db>] {
        &self.param_bindings
    }

    /// The shape of `binding` if it is a product parameter's, or an opaque
    /// part of one that a destructured parameter binds whole.
    pub(super) fn param_product(&self, binding: &LocalBinding<'db>) -> Option<&Shape<'db>> {
        param_product(&self.param_products, &self.transport_parts, binding)
    }

    /// Records that the name `pat` binds an opaque part of a destructured
    /// parameter, of `shape`, whole: a transport binding, as an opaque
    /// parameter is.
    pub(super) fn register_transport_part(&mut self, pat: PatId, shape: Shape<'db>) {
        self.transport_parts.push((pat, shape));
    }

    /// Records that parameter `idx` of `site` is a product of `shape`.
    pub(super) fn register_param_product(
        &mut self,
        site: ParamSite<'db>,
        idx: usize,
        shape: Shape<'db>,
    ) {
        self.param_products.push((site, idx, shape));
    }

    pub(super) fn lookup_binding_ty(&self, binding: &LocalBinding<'db>) -> TyId<'db> {
        match binding {
            LocalBinding::Local { pat, .. } => self
                .pat_ty
                .get(*pat)
                .copied()
                .flatten()
                .unwrap_or_else(|| TyId::invalid(self.db, InvalidCause::Other)),

            LocalBinding::Param { ty, .. } | LocalBinding::ParamPart { ty, .. } => *ty,

            LocalBinding::EffectParam { site, idx, .. } => self
                .resolved_effect_param_ty(*site, *idx)
                .unwrap_or_else(|| TyId::invalid(self.db, InvalidCause::Other)),
        }
    }

    pub(super) fn pat_binding(&self, pat: PatId) -> Option<LocalBinding<'db>> {
        self.pat_bindings[pat]
    }

    pub(super) fn consume_access(&mut self, expr: ExprId) {
        self.consumed_accesses.insert(expr);
    }

    pub(super) fn is_consumed_access(&self, expr: ExprId) -> bool {
        self.consumed_accesses.contains(&expr)
    }

    pub(super) fn open_matched_place(
        &mut self,
        expr: ExprId,
        prop: ExprProp<'db>,
        inspected: bool,
    ) {
        self.record_place_use(expr, PlaceUse::Borrow);
        self.matched_places.insert(expr);
        if inspected {
            self.inspected_places.insert(expr);
        }
        self.type_expr(expr, prop);
    }

    pub(super) fn is_matched_place(&self, expr: ExprId) -> bool {
        self.matched_places.contains(&expr)
    }

    pub(super) fn record_place_entry(&mut self, expr: ExprId) {
        self.place_entries.insert(expr);
    }

    /// Records whether `expr`, of type `!`, is typed as its context's type;
    /// a new check of `expr` starts without.
    pub(super) fn set_never_coercion(&mut self, expr: ExprId, coerced: bool) {
        if coerced {
            self.never_coercions.insert(expr);
        } else {
            self.never_coercions.remove(&expr);
        }
    }

    pub(super) fn register_builtin_op(&mut self, expr: ExprId, op: BuiltinOp) {
        self.builtin_ops.insert(expr, op);
    }

    pub(super) fn register_operator_assign(&mut self, expr: ExprId) {
        self.operator_assigns.insert(expr);
    }

    pub(super) fn record_unsafe_split(&mut self, tuple: ExprId) {
        self.unsafe_splits.insert(tuple);
    }

    pub(super) fn record_product_arg(&mut self, tuple: ExprId) {
        self.product_args.insert(tuple);
    }

    pub(super) fn is_product_arg(&self, expr: ExprId) -> bool {
        self.product_args.contains(&expr)
    }

    pub(super) fn record_value_call(&mut self, call: ExprId) {
        self.value_calls.insert(call);
    }

    pub(super) fn is_value_call(&self, call: ExprId) -> bool {
        self.value_calls.contains(&call)
    }

    /// Records that the function's own authority covers the resources the
    /// `with` value `expr` names.
    pub(super) fn cover_provider(&mut self, expr: ExprId) {
        self.covered_providers.insert(expr);
    }

    pub(super) fn record_yield_shape(&mut self, expr: ExprId, shape: Shape<'db>) {
        self.yield_shapes[expr] = Some(shape);
    }

    pub(super) fn is_yield_site(&self, expr: ExprId) -> bool {
        self.yield_shapes.get(expr).is_some_and(Option::is_some)
    }

    pub(super) fn is_unsafe_split(&self, expr: ExprId) -> bool {
        self.unsafe_splits.contains(&expr)
    }

    pub(super) fn binding_access(&self, binding: &LocalBinding<'db>) -> Option<BindingAccess> {
        binding_access(binding, |pat| self.pat_binding_modes[pat])
    }

    pub(super) fn binding_has_authority(&self, binding: &LocalBinding<'db>) -> bool {
        binding_has_authority(binding, |pat| self.pat_binding_modes[pat])
    }

    pub(super) fn local_borrow_provider(&self, pat: PatId) -> Option<AddressSpace> {
        self.local_borrow_providers[pat]
    }

    pub(super) fn set_local_borrow_provider(&mut self, pat: PatId, provider: Option<AddressSpace>) {
        self.local_borrow_providers[pat] = provider;
    }

    pub(super) fn set_pat_binding_mode(&mut self, pat: PatId, mode: PatBindingMode) {
        if self.pat_bindings[pat].is_some() {
            self.pat_binding_modes[pat] = Some(mode);
        }
    }

    pub(super) fn discard_pat_binding(&mut self, pat: PatId) {
        let Some(binding) = self.pat_bindings[pat].take() else {
            return;
        };
        self.local_borrow_providers[pat] = None;
        self.pat_binding_modes[pat] = None;
        self.pending_vars.retain(|_, pending| *pending != binding);
    }

    pub(super) fn effect_env_mut(&mut self) -> &mut keyed_effect_env::EffectEnv<'db> {
        &mut self.effect_env
    }

    pub(crate) fn effect_env(&self) -> &keyed_effect_env::EffectEnv<'db> {
        &self.effect_env
    }

    pub(super) fn reject_effect_call(&mut self, call: PendingEffectsTarget) {
        match call {
            PendingEffectsTarget::Call(expr) => self.reject_expr_for_lowering(expr),
            PendingEffectsTarget::Loop(stmt) => self.reject_stmt_for_lowering(stmt),
        }
    }

    pub(super) fn call_effect_args_mut(
        &mut self,
        call_expr: ExprId,
    ) -> Option<&mut Vec<super::ResolvedEffectArg<'db>>> {
        self.call_effect_args[call_expr].as_mut()
    }

    pub(super) fn push_call_effect_arg(
        &mut self,
        call_expr: ExprId,
        arg: super::ResolvedEffectArg<'db>,
    ) {
        self.call_effect_args[call_expr]
            .get_or_insert_default()
            .push(arg);
    }

    pub(super) fn enter_scope(&mut self, block: ExprId) {
        let (new_scope, owns_scope) = match block.data(self.db, self.body) {
            Partial::Present(Expr::Block(..)) => (ScopeId::Block(self.body, block), true),
            _ => (self.scope(), false),
        };

        let var_env = BlockEnv::new(new_scope, self.var_env.len(), owns_scope);
        self.var_env.push(var_env);
    }

    pub(super) fn enter_lexical_scope(&mut self) {
        let var_env = BlockEnv::new(self.scope(), self.var_env.len(), false);
        self.var_env.push(var_env);
    }

    pub(super) fn leave_scope(&mut self) {
        self.var_env.pop().unwrap();
    }

    /// Starts checking the body of a closure whose expression is in the
    /// current block. Its parameters are registered in a new scope.
    pub(super) fn enter_closure(&mut self, def: ClosureDef<'db>) {
        let state = CaptureState {
            parent: self.capture_owner(),
            boundary_block_idx: self.current_block_idx(),
            ..Default::default()
        };
        self.capture_states.insert(def.expr, state);
        self.closure_effects.insert(def.expr, Vec::new());
        self.closure_stack.push(ActiveClosure {
            def,
            enclosing_late_closure: self.late_closure.take(),
            enclosing_effects: std::mem::replace(
                &mut self.effect_env,
                keyed_effect_env::EffectEnv::new(),
            ),
            params: Vec::new(),
        });
        self.enter_lexical_scope();
    }

    pub(super) fn register_closure_param(
        &mut self,
        name: Option<IdentId<'db>>,
        binding: LocalBinding<'db>,
    ) {
        if let Some(active) = self.closure_stack.last_mut() {
            active.params.push(binding);
        }
        match name {
            Some(name) => self.register_var_in_current_scope(name, binding),
            None => {
                self.binding_block_idx
                    .insert(binding, self.current_block_idx());
            }
        }
    }

    /// A place may supply a view or just one projected value. Temporaries
    /// still evaluate their own operands, each with its own use.
    pub(super) fn record_place_use(&mut self, expr: ExprId, usage: PlaceUse<'db>) {
        if self.capture_owner().is_some() && self.expr_place(expr).is_some() {
            self.place_uses.insert(expr, usage);
        }
    }

    pub(super) fn record_capture_place(&mut self, expr: ExprId) {
        let Some(owner) = self.capture_owner() else {
            return;
        };
        let mut parents = Vec::new();
        let mut child = expr;
        for &parent in self.expr_stack.iter().rev().skip(1) {
            if parent == owner {
                break;
            }
            parents.push(parent);
            match parent.data(self.db, self.body) {
                Partial::Present(Expr::Field(base, _) | Expr::Bin(base, _, BinOp::Index))
                    if *base == child => {}
                Partial::Present(Expr::Tuple(elems)) if elems.contains(&child) => {}
                _ => break,
            }
            child = parent;
        }
        self.capture_state_mut(owner)
            .capture_uses
            .push(CaptureUse { expr, parents });
    }

    pub(super) fn record_pattern_value(&mut self, source: ExprId, ty: TyId<'db>) {
        let Some(place) = self.expr_place(source) else {
            return;
        };
        let PlaceBase::Binding(binding) = place.base;
        if let Some(owner) = self.capture_owner()
            && self
                .capture_state_mut(owner)
                .captures
                .contains_key(&binding)
            && !place
                .projections
                .iter()
                .any(|step| matches!(step, PlaceProjection::Deref { .. }))
        {
            self.capture_state_mut(owner)
                .capture_values
                .insert((source, ty));
        }
    }

    /// Finds the longest typed projection into the captured binding. A
    /// projection's call result and a block's value are separate places.
    fn capture_projection(&self, base: ExprId, parent: ExprId) -> bool {
        if !matches!(
            self.expr_data(parent),
            Partial::Present(Expr::Field(operand, _) | Expr::Bin(operand, _, BinOp::Index))
                if *operand == base
        ) || self.semantic_expr_lowering.contains_key(&parent)
        {
            return false;
        }
        let (Some(base), Some(parent)) = (self.expr_place(base), self.expr_place(parent)) else {
            return false;
        };
        parent.base == base.base
            && parent.projections.starts_with(&base.projections)
            && !parent.projections[base.projections.len()..]
                .iter()
                .any(|projection| matches!(projection, PlaceProjection::Deref { .. }))
    }

    fn capture_value_use(
        &self,
        capture: CaptureUse,
        table: &mut UnificationTable<'db>,
        values: &mut CaptureValues<'db>,
        pending: &mut Vec<PendingCaptureUse<'db>>,
    ) {
        let mut site = capture.expr;
        let mut parents = capture.parents.into_iter().peekable();
        while let Some(&parent) = parents.peek() {
            if !self.capture_projection(site, parent) {
                break;
            }
            site = parent;
            parents.next();
        }
        if let Some(&usage) = self.place_uses.get(&site) {
            if let PlaceUse::Read(ty) = usage {
                values.insert((site, ty));
            }
            return;
        }

        let ty = self.typed_expr_ty(site);
        // Only actual grant forwarding counts here. A consumed mark on the
        // tail of an ordinary block does not change the tail's value read.
        if self.is_consumed_access(site)
            && self
                .typed_expr(site)
                .and_then(|prop| prop.shape)
                .is_some_and(|shape| shape.has_access())
        {
            return;
        }

        let mut operand = site;
        let mut tuple_path = Vec::new();
        for call in parents {
            let Partial::Present(data) = self.expr_data(call) else {
                break;
            };
            if let Expr::Tuple(elems) = data {
                let Some(index) = elems.iter().position(|&elem| elem == operand) else {
                    break;
                };
                tuple_path.push(index);
                operand = call;
                continue;
            }
            let Some(argument) = super::call_like_expr_args(data, self.is_value_call(call))
                .and_then(|args| args.iter().position(|&arg| arg == operand))
            else {
                break;
            };
            tuple_path.reverse();
            if let Some(callable) = self.callable_expr(call) {
                let params = callable
                    .params_resolving(self.db, |spread| {
                        normalize_ty(
                            self.db,
                            spread.fold_with(self.db, table),
                            self.scope(),
                            self.assumptions(),
                        )
                    })
                    .unwrap_or_else(|pending| pending.prefix);
                if let Some(param) = params.get(argument) {
                    let shape = param.shape.clone().fold_with(self.db, table);
                    if matches!(
                        operand_shape(&shape, &tuple_path, ty).param_mode(),
                        Some(FuncParamMode::View | FuncParamMode::Mut)
                    ) {
                        return;
                    }
                }
            } else if self.deferred.iter().any(|task| match task {
                DeferredTask::Method(method) => method.expr == call,
                DeferredTask::ClosureCall { expr, .. } => *expr == call,
                _ => false,
            }) {
                pending.push(PendingCaptureUse {
                    site,
                    ty,
                    call,
                    argument,
                    tuple_path,
                });
                return;
            }
            break;
        }
        values.insert((site, ty));
    }

    /// A nested closure builds its own environment from whole bindings.
    /// In the body itself a place used as a view contributes no value read.
    /// A pattern contributes only the components it takes by value.
    fn leave_closure(&mut self, expr: ExprId) -> (CaptureState<'db>, Vec<RowComponent<'db>>) {
        self.leave_scope();
        let active = self
            .closure_stack
            .pop()
            .expect("closure stack is non-empty");
        let env = std::mem::replace(&mut self.effect_env, active.enclosing_effects);
        self.late_closure = active.enclosing_late_closure;
        self.closure_envs.insert(expr, env);
        let effects = self.closure_row(expr);
        self.closure_infos[expr] = Some(ClosureInfo {
            params: active.params,
            captures: Vec::new(),
        });
        (
            self.capture_states
                .remove(&expr)
                .expect("active closure has capture state"),
            effects,
        )
    }

    fn closure_row(&self, expr: ExprId) -> Vec<RowComponent<'db>> {
        self.closure_effects[&expr]
            .iter()
            .map(|effect| RowComponent {
                name: effect.requirement.binding_name,
                key: effect.requirement.key.clone(),
                is_mut: effect.requirement.is_mut,
                key_syntax: effect.requirement.binding_ty,
            })
            .collect()
    }

    /// The component of the innermost closure's row keyed by `key`, added
    /// as `name` if the row has none, with its provider if it is new. A
    /// component required `mut` anywhere is `mut`. A new trait-keyed
    /// component's provider is assumed to implement the trait for the rest
    /// of the body. A call resumed after its row was fixed can only reuse
    /// a component with sufficient access.
    pub(super) fn closure_effect(
        &mut self,
        key: EffectRequirementKey<'db>,
        name: IdentId<'db>,
        key_syntax: HirTypeId<'db>,
        is_mut: bool,
    ) -> Option<(LocalBinding<'db>, Option<ProvidedEffect<'db>>)> {
        let db = self.db;
        // A trait-keyed component is keyed by its provider: `P: Trait`.
        let same_key = |held: &EffectRequirementKey<'db>| match (held, &key) {
            (EffectRequirementKey::Trait(held), EffectRequirementKey::Trait(key)) => {
                held.def(db) == key.def(db)
                    && held.args(db)[1..] == key.args(db)[1..]
                    && held.assoc_ty_bindings(db) == key.assoc_ty_bindings(db)
            }
            (held, key) => held == key,
        };
        let def = self.current_closure()?;
        let fixed = self.fixed_closure().is_some();
        let effects = self.closure_effects.get_mut(&def.expr)?;
        if let Some(effect) = effects
            .iter_mut()
            .find(|effect| same_key(&effect.requirement.key))
        {
            if fixed && is_mut && !effect.requirement.is_mut {
                return None;
            }
            effect.requirement.is_mut |= is_mut;
            effect.provider.is_mut |= is_mut;
            return Some((LocalBinding::effect_param(effect), None));
        }
        if fixed {
            return None;
        }
        let requirement = EffectRequirement {
            binding_name: name,
            key,
            is_mut,
            binding_site: EffectParamSite::Closure(def),
            binding_idx: effects.len() as u32,
            binding_ty: key_syntax,
        };
        let mut info = ResolvedEffectBindingInfo {
            provider: row_effect_provider(db, def.body.scope(), Some(def.expr), &requirement),
            requirement,
        };
        let provider_ty = info.provider.provider_ty;
        // The body assumes its provider meets the key. The key keeps the
        // trait's own `Self` for its provider, for the row's to fill.
        let bound = info
            .requirement
            .key
            .key_trait()
            .map(|key| super::super::instantiate_trait_self(db, key, provider_ty));
        if let EffectRequirementKey::Trait(inst) = info.requirement.key {
            info.requirement.key = EffectRequirementKey::Trait(inst.with_self_ty(db, provider_ty));
        }
        let binding = LocalBinding::effect_param(&info);
        // A row is forwarded whole, never provided.
        let provided = match info.requirement.key {
            EffectRequirementKey::Trait(_) => Some(provider_ty),
            ref key => key.binding_ty(db),
        }
        .map(|ty| ProvidedEffect {
            origin: EffectOrigin::Param(binding),
            ty,
            is_mut: true,
        });
        effects.push(info);
        if let Some(bound) = bound {
            let mut preds = self.assumptions.list(db).to_vec();
            preds.push(bound);
            self.assumptions = PredicateListId::new(db, preds).extend_all_bounds(db);
        }
        Some((binding, provided))
    }

    /// A lexical body or an outstanding dispatch can strengthen a row
    /// component to `mut`. An ordinary late call can only use it as recorded.
    pub(super) fn require_mut_closure_effect(
        &mut self,
        closure: ClosureDef<'db>,
        idx: usize,
    ) -> bool {
        let open = self.dispatch_owner == Some(closure.expr)
            || self
                .closure_stack
                .iter()
                .any(|active| active.def == closure);
        let Some(effect) = self
            .closure_effects
            .get_mut(&closure.expr)
            .and_then(|effects| effects.get_mut(idx))
        else {
            return false;
        };
        if open {
            effect.requirement.is_mut = true;
            effect.provider.is_mut = true;
        }
        effect.requirement.is_mut
    }

    fn current_closure(&self) -> Option<ClosureDef<'db>> {
        self.late_closure
            .as_ref()
            .map(|(def, _)| *def)
            .or_else(|| self.closure_stack.last().map(|active| active.def))
    }

    /// Where a call checked now is: see `CallSite`.
    pub(super) fn call_site(&self) -> CallSite<'db> {
        CallSite {
            frames: self.effect_env.with_frames(),
            scope: self.scope(),
            region: self
                .current_closure()
                .map_or(CallRegion::Body, CallRegion::Lexical),
            arguments: None,
        }
    }

    /// A call awaiting ownership-dependent lookup can still contribute
    /// effects even with no arguments. Keep the enclosing environments open
    /// until the call and any work it passes on have both finished.
    pub(super) fn defer_dispatch(&mut self, site: &mut CallSite<'db>) {
        // A fixed body may wait for another closure's row without
        // acquiring permission to extend its own environment.
        let Some(expr) = self.capture_owner() else {
            return;
        };
        let CallRegion::Lexical(def) = site.region else {
            unreachable!("only a closure can retain a dispatch")
        };
        debug_assert_eq!(def.expr, expr);
        site.region = CallRegion::Extending(def);
        let mut owner = Some(expr);
        while let Some(expr) = owner {
            let state = self.capture_state_mut(expr);
            state.pending_dispatches += 1;
            owner = state.parent;
        }
    }

    pub(super) fn continues_dispatch(&self) -> bool {
        self.dispatch_owner.is_some() && self.dispatch_owner == self.capture_owner()
    }

    /// A selected parameter can supply context even to a previously
    /// typed argument, for example when the parameter expects `Type`.
    pub(super) fn save_argument_scopes(&self, site: &mut CallSite<'db>) {
        site.arguments = Some(DeferredArguments {
            scopes: self.var_env.clone(),
        });
    }

    pub(super) fn replace_scope(&mut self, scope: ScopeId<'db>) -> ScopeId<'db> {
        std::mem::replace(&mut self.var_env.last_mut().unwrap().scope, scope)
    }

    /// Restore the lookup scope independently of the local bindings needed
    /// for contextual arguments. Zero-argument calls can name block items.
    pub(super) fn enter_call_site(&mut self, site: &mut CallSite<'db>) -> CallContext<'db> {
        let previous = CallContext {
            scope: self.replace_scope(site.scope),
            arguments: site.arguments.take().map(|mut args| {
                std::mem::swap(&mut args.scopes, &mut self.var_env);
                args
            }),
            dispatch_owner: self.dispatch_owner,
        };
        self.dispatch_owner = site.extension();
        debug_assert!(
            site.closure().is_some() || self.closure_stack.is_empty(),
            "a call outside closures resolves after them"
        );
        if let Some(def) = site.closure()
            && self
                .closure_stack
                .last()
                .is_none_or(|active| active.def != def)
        {
            let env = self
                .closure_envs
                .remove(&def.expr)
                .expect("a checked closure keeps its effect environment");
            let enclosing = std::mem::replace(&mut self.effect_env, env);
            self.late_closure = Some((def, enclosing));
            // A closure-local pass handles only its active definition. A
            // completed definition is resumed from the body-wide pass.
            debug_assert!(self.closure_stack.is_empty());
        }
        self.effect_env.reopen_with_frames(site.frames.clone());
        previous
    }

    pub(super) fn leave_call_site(&mut self, previous: CallContext<'db>) {
        if let Some(args) = previous.arguments {
            self.var_env = args.scopes;
        }
        self.replace_scope(previous.scope);
        self.dispatch_owner = previous.dispatch_owner;
        self.effect_env.close_with_frames();
        if let Some((def, enclosing)) = self.late_closure.take() {
            let env = std::mem::replace(&mut self.effect_env, enclosing);
            self.closure_envs.insert(def.expr, env);
        }
    }

    /// Ordinary calls resumed after lexical exit cannot extend the row.
    pub(super) fn fixed_closure(&self) -> Option<ClosureDef<'db>> {
        let (def, _) = self.late_closure.as_ref()?;
        (self.dispatch_owner != Some(def.expr)).then_some(*def)
    }

    pub(super) fn in_closure(&self) -> bool {
        self.current_closure().is_some()
    }

    /// Whether the body is a `Drop::drop`, which declares no effects.
    pub(super) fn in_drop(&self) -> bool {
        matches!(self.owner, BodyOwner::Func(func, _) if implements_drop(self.db, func))
    }

    pub(super) fn record_access_capture(
        &mut self,
        expr: ExprId,
        binding: LocalBinding<'db>,
        ty: TyId<'db>,
    ) {
        self.access_captures.push((expr, binding, ty));
    }

    pub(super) fn take_access_captures(&mut self) -> Vec<(ExprId, LocalBinding<'db>, TyId<'db>)> {
        std::mem::take(&mut self.access_captures)
    }

    /// Only these bodies still collect captures and effects. A frozen
    /// closure is a lookup context, never an owner of new deferred work.
    fn capture_owner(&self) -> Option<ExprId> {
        self.closure_stack
            .last()
            .map(|active| active.def.expr)
            .or(self.dispatch_owner)
    }

    fn capture_state_mut(&mut self, expr: ExprId) -> &mut CaptureState<'db> {
        self.capture_states
            .get_mut(&expr)
            .expect("an unfinished dispatch keeps its ancestors open")
    }

    pub(super) fn binding_is_capture(&self, binding: LocalBinding<'db>) -> bool {
        let owner = self
            .capture_owner()
            .and_then(|expr| self.capture_states.get(&expr));
        self.binding_block_idx
            .get(&binding)
            .zip(owner)
            .is_some_and(|(&idx, state)| idx <= state.boundary_block_idx)
    }

    pub(super) fn record_capture(&mut self, binding: LocalBinding<'db>, ty: TyId<'db>) {
        let Some(&idx) = self.binding_block_idx.get(&binding) else {
            return;
        };
        // Constructing a child transfers a whole binding, even if the
        // child uses only one field. Stop at the closure defining it.
        let mut owner = self.capture_owner();
        let mut child = None;
        while let Some(expr) = owner {
            let state = self.capture_state_mut(expr);
            if idx > state.boundary_block_idx {
                break;
            }
            state.captures.entry(binding).or_insert(ty);
            if let Some(child) = child {
                state.capture_values.insert((child, ty));
            }
            child = Some(expr);
            owner = state.parent;
        }
    }

    pub(super) fn expect_closure(&mut self, expr: ExprId, expectation: ClosureExpectation<'db>) {
        self.closure_expectations.insert(expr, expectation);
    }

    pub(super) fn take_closure_expectation(
        &mut self,
        expr: ExprId,
    ) -> Option<ClosureExpectation<'db>> {
        self.closure_expectations.remove(&expr)
    }

    pub(super) fn enter_expr(&mut self, expr: ExprId) {
        self.expr_stack.push(expr);
    }

    pub(super) fn leave_expr(&mut self) {
        self.expr_stack.pop();
    }

    pub(super) fn parent_expr(&self) -> Option<ExprId> {
        self.expr_stack.iter().nth_back(1).copied()
    }

    pub(super) fn reject_expr_for_lowering(&mut self, expr: ExprId) {
        self.rejected_exprs.insert(expr);
    }

    pub(super) fn reject_stmt_for_lowering(&mut self, stmt: StmtId) {
        self.rejected_stmts.insert(stmt);
    }

    pub(super) fn type_expr(&mut self, expr: ExprId, typed: ExprProp<'db>) {
        self.expr_ty[expr] = Some(typed);
    }

    pub(super) fn type_pat(&mut self, pat: PatId, ty: TyId<'db>) {
        self.pat_ty[pat] = Some(ty);
    }

    pub(super) fn pat_ty(&self, pat: PatId) -> Option<TyId<'db>> {
        self.pat_ty.get(pat).copied().flatten()
    }

    pub(super) fn alloc_validated_pat(&mut self, pat: ValidatedPat<'db>) -> ValidatedPatId {
        self.pattern_store.alloc(pat)
    }

    pub(super) fn set_pattern_status(&mut self, pat: PatId, status: PatternAnalysisStatus) {
        match status {
            PatternAnalysisStatus::Ready(root) => self.pattern_store.set_root(pat, root),
            PatternAnalysisStatus::Invalid => self.pattern_store.clear_root(pat),
        }
        self.pattern_status[pat] = status;
    }

    /// Registers a new pending binding.
    ///
    /// This function adds a binding to the list of pending variables. If a
    /// binding with the same name already exists, it returns the existing
    /// binding. Otherwise, it returns `None`.
    ///
    /// To flush pending bindings to the designated scope, call
    /// [`flush_pending_bindings`] in the scope.
    ///
    /// # Arguments
    ///
    /// * `name` - The identifier of the variable.
    /// * `binding` - The local binding to be registered.
    ///
    /// # Returns
    ///
    /// * `Some(LocalBinding)` if a binding with the same name already exists.
    /// * `None` if the binding was successfully registered.
    pub(super) fn register_pending_binding(
        &mut self,
        name: IdentId<'db>,
        binding: LocalBinding<'db>,
    ) -> Option<LocalBinding<'db>> {
        // Also store in pat_bindings for transfer to TypedBody
        if let LocalBinding::Local { pat, .. } = binding {
            self.pat_bindings[pat] = Some(binding);
            if self.pat_binding_modes[pat].is_none() {
                self.pat_binding_modes[pat] = Some(PatBindingMode::ByValue);
            }
        }
        self.pending_vars.insert(name, binding)
    }

    /// The binding `name` names at this point of the body, if a binding has
    /// it.
    pub(super) fn visible_binding(&self, name: IdentId<'db>) -> Option<LocalBinding<'db>> {
        (0..=self.current_block_idx())
            .rev()
            .find_map(|idx| self.get_block(idx).lookup_var(name))
    }

    /// Flushes all pending variable bindings into the current variable
    /// environment.
    ///
    /// This function moves all pending bindings from the `pending_vars` map
    /// into the latest `BlockEnv` in `var_env`. After this operation, the
    /// `pending_vars` map will be empty.
    pub(super) fn flush_pending_bindings(&mut self) {
        let block_idx = self.current_block_idx();
        let pending: Vec<_> = self.pending_vars.drain().collect();
        for (name, binding) in pending {
            let frame_id = self.binding_quote_frame(binding);
            self.var_env
                .last_mut()
                .unwrap()
                .register_var(name, frame_id, binding);
            self.binding_block_idx.insert(binding, block_idx);
        }
    }

    pub(super) fn clear_pending_bindings(&mut self) {
        self.pending_vars.clear();
    }

    pub(super) fn register_trait_obligation(&mut self, obligation: TraitObligation<'db>) {
        self.deferred.push(DeferredTask::Obligation(obligation))
    }

    pub(super) fn deferred_len(&self) -> usize {
        self.deferred.len()
    }

    pub(super) fn truncate_deferred_tasks(&mut self, len: usize) {
        self.deferred.truncate(len);
    }

    pub(super) fn register_pending_method(&mut self, pending: PendingMethod<'db>) {
        self.deferred.push(DeferredTask::Method(pending))
    }

    pub(super) fn register_pending_closure_call(&mut self, expr: ExprId, site: CallSite<'db>) {
        self.deferred.push(DeferredTask::ClosureCall { expr, site });
    }

    /// The goals of the trait obligations that still wait.
    pub(super) fn pending_obligation_goals(&self) -> Vec<TraitInstId<'db>> {
        self.deferred
            .iter()
            .filter_map(|task| match task {
                DeferredTask::Obligation(obligation) => Some(obligation.goal),
                _ => None,
            })
            .collect()
    }

    /// The retained type equalities that still wait.
    pub(super) fn pending_type_equalities(&self) -> Vec<TypeEquality<'db>> {
        self.deferred
            .iter()
            .filter_map(|task| match task {
                DeferredTask::TypeEquality(equality) => Some(equality.clone()),
                _ => None,
            })
            .collect()
    }

    pub(super) fn register_pending_effects(&mut self, pending: PendingEffects<'db>) {
        self.deferred.push(DeferredTask::Effects(pending))
    }

    pub(super) fn take_pending_effects(&mut self) -> Vec<PendingEffects<'db>> {
        let mut effects = Vec::new();
        self.deferred.retain(|task| match task {
            DeferredTask::Effects(pending) => {
                effects.push(pending.clone());
                false
            }
            _ => true,
        });
        effects
    }

    /// The effect providers of the call `expr`, resolved after it was
    /// registered.
    pub(super) fn set_call_effect_providers(
        &mut self,
        expr: ExprId,
        providers: &[EffectProviderSpecialization<'db>],
    ) {
        if let Some(callable) = &mut self.callables[expr] {
            *callable.effect_providers_mut() = providers.to_vec();
        }
        if let Some(lowering) = self.semantic_expr_lowering.get_mut(&expr) {
            *lowering.callable_mut().effect_providers_mut() = providers.to_vec();
        }
    }

    pub(super) fn for_loop_plan(&self, stmt: StmtId) -> Option<&ForLoopPlan<'db>> {
        self.for_loop_plans[stmt].as_ref()
    }

    pub(super) fn set_for_loop_call(
        &mut self,
        stmt: StmtId,
        step: usize,
        call: super::stmt::ForLoopCall<'db>,
    ) {
        if let Some(plan) = &mut self.for_loop_plans[stmt] {
            plan.calls[step] = call;
        }
    }

    /// Retry a closure's own calls and the constraints that can settle
    /// them together. Never resume a sibling's call in this environment.
    pub(super) fn pending_round(
        &mut self,
        closure: Option<ClosureDef<'db>>,
    ) -> Option<Vec<DeferredTask<'db>>> {
        let Some(def) = closure else {
            return Some(self.take_deferred_tasks());
        };
        let local = |site: &CallSite<'db>| site.closure() == Some(def);
        if !self
            .deferred
            .iter()
            .any(|task| task.call_site().is_some_and(local))
        {
            return None;
        }
        Some(
            self.deferred
                .extract_if(.., |task| task.call_site().is_none_or(local))
                .collect(),
        )
    }

    pub(super) fn record_try_plan(&mut self, expr: ExprId, plan: super::TryPlan) {
        self.try_plans[expr] = Some(plan);
    }

    pub(super) fn register_try_exit(&mut self, exit: TryExit<'db>) {
        self.deferred.push(DeferredTask::TryExit(exit));
    }

    pub(super) fn register_pending_negation(&mut self, pending: PendingNegation) {
        self.deferred.push(DeferredTask::Negation(pending))
    }

    pub(super) fn take_pending_negation(&mut self, expr: ExprId) {
        self.deferred.retain(
            |task| !matches!(task, DeferredTask::Negation(pending) if pending.expr == expr),
        );
    }

    pub(super) fn register_type_equality(&mut self, equality: TypeEquality<'db>) {
        self.deferred.push(DeferredTask::TypeEquality(equality))
    }

    /// Completes the type checking environment by finalizing pending trait
    /// obligations and folding types with the unification table.
    ///
    /// # Arguments
    ///
    /// * `table` - A mutable reference to the unification table used for type
    ///   unification.
    ///
    /// # Returns
    ///
    /// * A tuple containing the `TypedBody` and a vector of `FuncBodyDiag`.
    ///
    /// The `TypedBody` includes the body of the function, pattern types,
    /// expression types, and callables, all of which have been folded with
    /// the unification table.
    ///
    pub(super) fn finish(mut self, table: &mut UnificationTable<'db>) -> TypedBody<'db> {
        let mut prober = Prober::new(table, self.scope(), &self.finalized_closures);
        prober.finalizing = true;

        self.expr_ty
            .values_mut()
            .flatten()
            .for_each(|ty| *ty = ty.clone().fold_with(self.db, &mut prober));

        self.pat_ty
            .values_mut()
            .flatten()
            .for_each(|ty| *ty = ty.fold_with(self.db, &mut prober));
        self.yield_shapes
            .values_mut()
            .flatten()
            .for_each(|shape| *shape = shape.clone().fold_with(self.db, &mut prober));

        self.const_refs
            .values_mut()
            .flatten()
            .for_each(|cref| *cref = (*cref).fold_with(self.db, &mut prober));

        self.call_effect_args
            .values_mut()
            .flatten()
            .for_each(|args| {
                for arg in args {
                    arg.instantiated_key_ty = arg
                        .instantiated_key_ty
                        .map(|ty| ty.fold_with(self.db, &mut prober));
                    arg.provider_target_ty = arg
                        .provider_target_ty
                        .map(|ty| ty.fold_with(self.db, &mut prober));
                }
            });
        let assumptions = self.assumptions.fold_with(self.db, &mut prober);
        let signature = self.signature.fold_with(self.db, &mut prober);
        let pattern_store = self.pattern_store.fold_with(self.db, &mut prober);

        self.semantic_expr_lowering
            .values_mut()
            .for_each(|lowering| *lowering = lowering.clone().fold_with(self.db, &mut prober));
        self.record_init_lowering
            .values_mut()
            .flatten()
            .for_each(|lowering| *lowering = (*lowering).fold_with(self.db, &mut prober));

        self.for_loop_plans
            .values_mut()
            .flatten()
            .for_each(|plan| *plan = plan.clone().fold_with(self.db, &mut prober));
        // Each trait goal a call or constant uses is now final: prove it once,
        // here, for every later stage.
        let solve_cx = TraitSolveCx::new(self.db, prober.scope).with_assumptions(assumptions);
        for callable in self
            .semantic_expr_lowering
            .values_mut()
            .flat_map(SemanticExprLowering::callables_mut)
        {
            callable.record_evidence(self.db, solve_cx, &mut prober.pending);
            callable.record_bound_evidence(self.db, solve_cx);
        }
        for plan in self.for_loop_plans.values_mut().flatten() {
            for call in &mut plan.calls {
                call.callable
                    .record_evidence(self.db, solve_cx, &mut prober.pending);
                call.callable.record_bound_evidence(self.db, solve_cx);
            }
        }
        for const_ref in self.const_refs.values_mut().flatten() {
            if let ConstRef::TraitConst { use_, evidence, .. } = const_ref {
                *evidence = prove_reporting(
                    self.db,
                    use_.solve_cx(self.db),
                    use_.inst(),
                    &mut prober.pending,
                );
            }
            const_ref.record_bound_evidence(self.db);
        }
        self.closure_infos
            .values_mut()
            .flatten()
            .for_each(|info| *info = info.clone().fold_with(self.db, &mut prober));
        self.path_applications
            .iter_mut()
            .for_each(|(_, ty)| *ty = ty.fold_with(self.db, &mut prober));
        let mut expr_place = SecondaryMap::new();
        let mut expr_places: PrimaryMap<super::ExprPlaceId, Place<'db>> = PrimaryMap::new();
        for expr in self.body.exprs(self.db).keys() {
            if let Some(place) = Place::from_expr_in_body(
                self.db,
                self.body,
                expr,
                |expr| self.expr_ty[expr].as_ref().and_then(|prop| prop.binding),
                |expr| {
                    self.expr_ty[expr].as_ref().map_or_else(
                        || TyId::invalid(self.db, InvalidCause::Other),
                        |prop| prop.ty,
                    )
                },
                |expr| self.place_entries.contains(&expr),
            ) {
                let place_id = expr_places.push(place);
                expr_place[expr] = place_id.into();
            }
        }
        let result_ty = self.expr_ty[self.body.expr(self.db)].as_ref().map_or_else(
            || TyId::invalid(self.db, InvalidCause::Other),
            |prop| prop.ty,
        );

        TypedBodyTables {
            pending_dependency: self
                .pending_dependency
                .or_else(|| prober.pending.map(|reason| reason.message().to_owned())),
            written_target_types: Vec::new(),
            body: Some(self.body),
            result_ty,
            signature,
            assumptions,
            pat_ty: self.pat_ty,
            expr_ty: self.expr_ty,
            rejected_exprs: self.rejected_exprs,
            rejected_stmts: self.rejected_stmts,
            try_plans: self.try_plans,
            yield_shapes: self.yield_shapes,
            place_entries: self.place_entries,
            never_coercions: self.never_coercions,
            unsafe_splits: self.unsafe_splits,
            product_args: self.product_args,
            value_calls: self.value_calls,
            builtin_ops: self.builtin_ops,
            operator_assigns: self.operator_assigns,
            matched_places: self.matched_places,
            inspected_places: self.inspected_places,
            covered_providers: self.covered_providers,
            const_refs: self.const_refs,
            value_path_refs: self.value_path_refs,
            type_construct_lowerings: self.type_construct_lowerings,
            semantic_expr_lowering: self.semantic_expr_lowering,
            record_init_lowering: self.record_init_lowering,
            closure_infos: self.closure_infos,
            resolved_field_index: self.resolved_field_index,
            call_effect_args: self.call_effect_args,
            return_borrow_provider: None,
            param_bindings: self.param_bindings,
            input_bindings: self.input_bindings,
            param_products: self.param_products,
            transport_parts: self.transport_parts,
            pat_bindings: self.pat_bindings,
            pat_binding_modes: self.pat_binding_modes,
            pattern_store,
            pattern_status: self.pattern_status,
            for_loop_plans: self.for_loop_plans,
            expr_place,
            expr_places,
            path_applications: self.path_applications,
            const_dependencies: self.const_dependencies,
        }
        .into()
    }

    pub(super) fn expr_data(&self, expr: ExprId) -> &'db Partial<Expr<'db>> {
        expr.data(self.db, self.body)
    }

    pub(super) fn stmt_data(&self, stmt: StmtId) -> &'db Partial<Stmt<'db>> {
        stmt.data(self.db, self.body)
    }

    pub(crate) fn scope(&self) -> ScopeId<'db> {
        self.var_env.last().unwrap().scope
    }

    pub(super) fn current_block_idx(&self) -> usize {
        self.var_env.last().unwrap().idx
    }

    pub(super) fn get_block(&self, idx: usize) -> &BlockEnv<'db> {
        &self.var_env[idx]
    }

    pub(super) fn take_deferred_tasks(&mut self) -> Vec<DeferredTask<'db>> {
        std::mem::take(&mut self.deferred)
    }
}

impl<'db> TyChecker<'db> {
    pub(super) fn leave_closure(
        &mut self,
        def: ClosureDef<'db>,
        params: Vec<Shape<'db>>,
        ret: TyId<'db>,
    ) -> ClosureTy<'db> {
        let (mut state, effects) = self.env.leave_closure(def.expr);
        let parent_args = match self.env.owner() {
            BodyOwner::Func(func, _) => CallableDef::Func(func).params(self.db).to_vec(),
            _ => Vec::new(),
        };
        let (captures, kind) = self.closure_captures(def, &mut state, self.env.assumptions());
        let initial = ClosureTy::new(
            self.db,
            def,
            parent_args,
            captures,
            kind,
            params,
            ret,
            effects,
        );
        if state.pending_dispatches != 0 {
            state.initial = Some(initial);
            self.env.capture_states.insert(def.expr, state);
        }
        initial
    }

    fn closure_captures(
        &mut self,
        def: ClosureDef<'db>,
        state: &mut CaptureState<'db>,
        assumptions: PredicateListId<'db>,
    ) -> (Vec<TyId<'db>>, ClosureCallKind<'db>) {
        let db = self.db;
        let mut pending = Vec::new();
        for capture in state.capture_uses.drain(..) {
            self.env.capture_value_use(
                capture,
                &mut self.table,
                &mut state.capture_values,
                &mut pending,
            );
        }
        // An operand's mode can settle independently of the capture list.
        for operand in pending {
            let shape = self.table.new_var(TyVarSort::General, &Kind::Shape);
            state.deferred.push((operand.site, operand.ty, shape));
            self.capture_operands
                .entry(operand.call)
                .or_default()
                .push((operand, shape));
        }
        let mut prober = Prober::inference(
            &mut self.table,
            def.body.scope(),
            &self.env.finalized_closures,
        );
        let captures = state
            .captures
            .values()
            .map(|ty| ty.fold_with(db, &mut prober))
            .collect::<Vec<_>>();
        let kind = if state.pending_dispatches != 0 {
            ClosureCallKind::Inferred {
                captures_open: Some(self.fresh_ty()),
                assumptions,
                reads: Vec::new(),
                pending_disposal: Vec::new(),
                requires_owned: false,
            }
        } else {
            let info = self.env.closure_infos[def.expr]
                .as_mut()
                .expect("closure has left lexical scope");
            info.captures = state
                .captures
                .iter()
                .map(|(&binding, &ty)| ClosureCapture { binding, ty })
                .collect();
            let deferred = state
                .deferred
                .drain(..)
                .map(|(site, ty, shape)| {
                    (
                        site,
                        ty.fold_with(db, &mut prober),
                        shape.fold_with(db, &mut prober),
                    )
                })
                .collect();
            let values = state
                .capture_values
                .iter()
                .map(|&(site, ty)| (site, ty.fold_with(db, &mut prober)));
            ClosureCallKind::classify(
                db,
                def.body.scope(),
                assumptions,
                &captures,
                values,
                deferred,
            )
        };
        (captures, kind)
    }

    pub(super) fn complete_dispatch(&mut self, site: CallSite<'db>) {
        let mut owner = site.extension();
        while let Some(expr) = owner {
            let state = self.env.capture_state_mut(expr);
            owner = state.parent;
            state.pending_dispatches -= 1;
            if state.pending_dispatches == 0 && state.initial.is_some() {
                let state = self.env.capture_states.remove(&expr).unwrap();
                self.finalize_closure(state);
            }
        }
    }

    fn finalize_closure(&mut self, mut state: CaptureState<'db>) {
        let initial = state
            .initial
            .take()
            .expect("only a completed body can be finalized");
        let db = self.db;
        let def = initial.def(db);
        let ClosureCallKind::Inferred {
            captures_open: Some(gate),
            ..
        } = *initial.call_kind(db)
        else {
            unreachable!("only open closures wait for dispatch")
        };
        let (captures, kind) = self.closure_captures(def, &mut state, self.env.assumptions());
        let finalized =
            initial.with_environment(db, captures, kind, self.env.closure_row(def.expr));
        self.env.finalized_closures.insert(def, finalized);
        self.equate_ty(gate, TyId::unit(db), def.expr.span(def.body).into());
    }

    /// An unresolved call will receive its own diagnostic. Do not expose its
    /// private inference term in the typed body used for error recovery.
    pub(super) fn close_unresolved_captures(&mut self) {
        debug_assert!(self.env.closure_stack.is_empty());
        let mut remaining: Vec<_> = self
            .env
            .capture_states
            .drain()
            .map(|(_, state)| state)
            .collect();
        remaining.sort_by_key(|state| std::cmp::Reverse(state.boundary_block_idx));
        for mut state in remaining {
            state.pending_dispatches = 0;
            self.finalize_closure(state);
        }
    }

    pub(super) fn seed_effect_witnesses(&mut self) {
        match self.env.owner {
            BodyOwner::Func(func, mode) => self.seed_func_effect_witnesses(func, mode),
            BodyOwner::Const(const_) => self.seed_const_effect_witnesses(const_),
            BodyOwner::ModGenerate { mod_, .. } => self.seed_mod_generate_effect_witnesses(mod_),
            BodyOwner::AnonConstBody { body, .. } => {
                if let Some(ItemKind::Const(const_)) = body.scope().parent_item(self.db)
                    && const_.body(self.db).to_opt() == Some(body)
                {
                    self.seed_const_effect_witnesses(const_);
                }
            }
            BodyOwner::Closure { .. } => {}
            BodyOwner::ContractInit { .. } | BodyOwner::ContractRecvArm { .. } => {
                self.seed_contract_effect_witnesses();
            }
        }
    }

    fn seed_const_effect_witnesses(&mut self, const_: Const<'db>) {
        self.seed_site_effect_witnesses(EffectParamSite::Const(const_), const_.scope());
    }

    fn seed_mod_generate_effect_witnesses(&mut self, mod_: Mod<'db>) {
        let parent_scope = mod_.scope().parent(self.db).unwrap_or_else(|| mod_.scope());
        self.seed_site_effect_witnesses(EffectParamSite::ModGenerate(mod_), parent_scope);
    }

    fn seed_site_effect_witnesses(&mut self, site: EffectParamSite<'db>, scope: ScopeId<'db>) {
        let assumptions = self.env.base_assumptions();

        for binding in crate::core::semantic::effect_requirements_for_site(self.db, site) {
            if !matches!(
                binding.key.kind(),
                EffectKeyKind::Type | EffectKeyKind::Trait
            ) {
                continue;
            }

            let idx = binding.binding_idx as usize;
            let Some(resolved_binding) = self.env.resolved_effect_binding(site, idx) else {
                continue;
            };
            let local_binding = LocalBinding::effect_param(&resolved_binding);
            let provided = ProvidedEffect {
                origin: EffectOrigin::Param(local_binding),
                ty: EffectEnvView::new(site)
                    .visible_effect_binding_ty(self.db, idx)
                    .unwrap_or_else(|| self.env.lookup_binding_ty(&local_binding)),
                is_mut: local_binding.is_mut(),
            };

            if let Some(req) = EffectRequirementDecl::from_effect_requirement(self.db, &binding)
                && let Some(forwarder) =
                    seed_forwarder_from_requirement(self, &req, provided, scope, assumptions)
            {
                self.env
                    .effect_env_mut()
                    .insert_forwarder(self.db, forwarder, scope, assumptions);
            }
        }
    }

    fn seed_func_effect_witnesses(&mut self, func: Func<'db>, mode: Option<BorrowKind>) {
        let assumptions = self.env.base_assumptions();
        let site = EffectParamSite::Func(func, mode);
        let mut forwarders: Vec<EffectForwarder<'db, ProvidedEffect<'db>>> = Vec::new();

        for binding in func.effect_requirements(self.db, mode) {
            if !matches!(
                binding.key.kind(),
                EffectKeyKind::Type | EffectKeyKind::Trait
            ) {
                continue;
            }

            let idx = binding.binding_idx as usize;
            let resolved_binding = self
                .env
                .resolved_effect_binding(site, idx)
                .unwrap_or_else(|| panic!("missing provider binding for effect at index {idx}"));
            let local_binding = LocalBinding::effect_param(&resolved_binding);
            let provided = ProvidedEffect {
                origin: EffectOrigin::Param(local_binding),
                ty: EffectEnvView::new(site)
                    .visible_effect_binding_ty(self.db, idx)
                    .unwrap_or_else(|| self.env.lookup_binding_ty(&local_binding)),
                is_mut: local_binding.is_mut(),
            };

            if let Some(req) = EffectRequirementDecl::from_effect_requirement(self.db, binding)
                && let Some(forwarder) =
                    seed_forwarder_from_requirement(self, &req, provided, func.scope(), assumptions)
            {
                forwarders.push(forwarder);
            }
        }

        let declared_len = forwarders.len();
        for component in self.env.row_components().to_vec() {
            let local_binding = LocalBinding::effect_param(&component);
            let provided = ProvidedEffect {
                origin: EffectOrigin::Param(local_binding),
                ty: self.env.lookup_binding_ty(&local_binding),
                is_mut: local_binding.is_mut(),
            };
            if let Some(req) =
                EffectRequirementDecl::from_effect_requirement(self.db, &component.requirement)
                && let Some(forwarder) =
                    seed_forwarder_from_requirement(self, &req, provided, func.scope(), assumptions)
            {
                if let Some(existing) = forwarders[declared_len..]
                    .iter_mut()
                    .find(|existing| existing.key == forwarder.key)
                {
                    if !existing.provider.is_mut && forwarder.provider.is_mut {
                        *existing = forwarder;
                    }
                } else {
                    forwarders.push(forwarder);
                }
            }
        }

        for forwarder in forwarders {
            self.env.effect_env_mut().insert_forwarder(
                self.db,
                forwarder,
                func.scope(),
                assumptions,
            );
        }
    }

    fn seed_contract_effect_witnesses(&mut self) {
        let Some((_contract, view)) = self.env.contract_effect_env_view() else {
            return;
        };

        let assumptions = self.env.base_assumptions();
        for binding in view.requirements(self.db) {
            let Some(req) = EffectRequirementDecl::from_effect_requirement(self.db, &binding)
            else {
                continue;
            };
            let Some(provider) = self.contract_effect_provider(&binding) else {
                continue;
            };
            self.seed_constrained_contract_requirement_witness(
                &req,
                provider,
                self.env.effect_binding_scope(binding.binding_site),
                assumptions,
            );
        }
    }

    fn contract_effect_provider(
        &self,
        binding: &EffectRequirement<'db>,
    ) -> Option<ProvidedEffect<'db>> {
        let idx = binding.binding_idx as usize;
        let resolved_binding = self
            .env
            .resolved_effect_binding(binding.binding_site, idx)?;
        let local_binding = LocalBinding::effect_param(&resolved_binding);
        Some(ProvidedEffect {
            origin: EffectOrigin::Param(local_binding),
            ty: EffectEnvView::new(binding.binding_site)
                .visible_effect_binding_ty(self.db, idx)
                .unwrap_or_else(|| self.env.lookup_binding_ty(&local_binding)),
            is_mut: binding.is_mut,
        })
    }

    fn seed_constrained_contract_requirement_witness(
        &mut self,
        req: &EffectRequirementDecl<'db>,
        provider: ProvidedEffect<'db>,
        scope: ScopeId<'db>,
        assumptions: PredicateListId<'db>,
    ) -> bool {
        let snapshot = self.snapshot_state();
        let pattern = build_pattern_from_requirement_decl(self.db, req, scope, assumptions);
        let Some(key_path) = req.key_ty.as_path(self.db) else {
            self.rollback_state(snapshot);
            return false;
        };
        let span = provider.origin.span(self.db, self.body());
        let Some((witness, commit)) = self
            .build_keyed_witness_from_pattern_in_scope(
                pattern,
                key_path,
                provider,
                span,
                super::expr::KeyedWitnessBuildOptions {
                    scope: super::expr::KeyedWitnessBuildScope { scope, assumptions },
                    emit_diag: false,
                    mode: super::expr::WitnessBuildMode::SeededRequirement,
                },
            )
            .ok()
        else {
            self.rollback_state(snapshot);
            return false;
        };
        if !self.apply_effect_commit_plan(commit) {
            self.rollback_state(snapshot);
            return false;
        }
        self.commit_state(snapshot);
        self.env
            .effect_env_mut()
            .insert_witness(self.db, witness, scope, assumptions);
        true
    }
}

#[derive(Debug, Clone)]
pub(super) struct BlockEnv<'db> {
    pub(super) scope: ScopeId<'db>,
    pub(super) owns_scope: bool,
    pub(super) vars: FxHashMap<IdentId<'db>, Vec<(Option<usize>, LocalBinding<'db>)>>,
    idx: usize,
}

pub(super) fn compatible_frames(reference: Option<usize>, binding: Option<usize>) -> bool {
    match (reference, binding) {
        (Some(r), Some(b)) => r == b,
        _ => true,
    }
}

impl<'db> BlockEnv<'db> {
    pub(super) fn lookup_var(&self, var: IdentId<'db>) -> Option<LocalBinding<'db>> {
        self.vars
            .get(&var)
            .and_then(|entries| entries.last().map(|(_, b)| *b))
    }

    pub(super) fn lookup_var_for_frame(
        &self,
        var: IdentId<'db>,
        ref_frame: Option<usize>,
    ) -> Option<LocalBinding<'db>> {
        self.vars
            .get(&var)?
            .iter()
            .rev()
            .find_map(|&(bind_frame, binding)| {
                compatible_frames(ref_frame, bind_frame).then_some(binding)
            })
    }

    fn new(scope: ScopeId<'db>, idx: usize, owns_scope: bool) -> Self {
        Self {
            scope,
            owns_scope,
            vars: FxHashMap::default(),
            idx,
        }
    }

    fn register_var(
        &mut self,
        name: IdentId<'db>,
        frame_id: Option<usize>,
        var: LocalBinding<'db>,
    ) {
        self.vars.entry(name).or_default().push((frame_id, var));
    }
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash, SalsaValue)]
pub enum EffectParamSite<'db> {
    /// A function's effects, at the mode of the body that binds them (`None`
    /// for a function without one).
    Func(Func<'db>, Option<BorrowKind>),
    /// A `const` item's effects (e.g., `const X: T uses (Reflect) = ...`).
    Const(Const<'db>),
    /// Implicit compile-time effects (`CompileTime`, `Reflect`, `Assets`) for
    /// an expression-bodied generated module (`mod name = <expr>`).
    ModGenerate(Mod<'db>),
    Contract(Contract<'db>),
    ContractInit {
        contract: Contract<'db>,
    },
    ContractRecvArm {
        contract: Contract<'db>,
        recv_idx: u32,
        arm_idx: u32,
    },
    /// A closure's row: the effects its body uses that its own `with`
    /// blocks do not provide.
    Closure(ClosureDef<'db>),
}

impl<'db> EffectParamSite<'db> {
    /// The site naming effect slot `idx` of this one, as a provider source:
    /// both bodies of a `mut?` function share a slot whose effect is not
    /// `mut?`, so that what they pass it to is the same instance.
    pub fn slot_site(self, db: &'db dyn HirAnalysisDb, idx: u32) -> Self {
        match self {
            Self::Func(func, Some(_))
                if func
                    .effects(db)
                    .data(db)
                    .get(idx as usize)
                    .is_none_or(|effect| effect.mode != ModeMarker::MaybeMut) =>
            {
                Self::Func(func, None)
            }
            site => site,
        }
    }
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash, SalsaValue)]
pub enum ParamSite<'db> {
    Func(Func<'db>),
    ContractInit(Contract<'db>),
    /// A closure's parameter.
    Closure(ClosureDef<'db>),
    /// A closure body's environment: the closure value, its `self`.
    ClosureEnv(ClosureDef<'db>),
    /// Effect param that resolves to a contract field.
    EffectField(EffectParamSite<'db>),
}

fn param_span<'db>(
    db: &'db dyn HirAnalysisDb,
    site: ParamSite<'db>,
    idx: usize,
) -> DynLazySpan<'db> {
    match site {
        ParamSite::Func(func) => func.span().params().param(idx).name().into(),
        ParamSite::ContractInit(contract) => contract
            .span()
            .init_block()
            .params()
            .param(idx)
            .name()
            .into(),
        ParamSite::Closure(def) => def
            .expr
            .span(def.body)
            .into_closure_expr()
            .params()
            .param(idx)
            .name()
            .into(),
        ParamSite::ClosureEnv(def) => def.expr.span(def.body).into(),
        ParamSite::EffectField(effect_site) => effect_param_span(db, effect_site, idx),
    }
}

fn param_name<'db>(
    db: &'db dyn HirAnalysisDb,
    site: ParamSite<'db>,
    idx: usize,
) -> Option<IdentId<'db>> {
    match site {
        ParamSite::ClosureEnv(_) => Some(IdentId::make_self(db)),
        ParamSite::EffectField(effect_site) => effect_param_name(db, effect_site, idx),
        _ => hir_param(db, site, idx)?.name(),
    }
}

/// The shape of `binding` among `products` if it is a product parameter's,
/// the product its body destructures, or among `parts` if it binds an opaque
/// part of one whole.
pub(super) fn param_product<'a, 'db>(
    products: &'a [(ParamSite<'db>, usize, Shape<'db>)],
    parts: &'a [(PatId, Shape<'db>)],
    binding: &LocalBinding<'db>,
) -> Option<&'a Shape<'db>> {
    match binding {
        LocalBinding::Param { site, idx, .. } => {
            products.iter().find_map(|(param_site, param, product)| {
                (param_site == site && param == idx).then_some(product)
            })
        }
        LocalBinding::Local { pat, .. } => parts
            .iter()
            .find_map(|(part, shape)| (part == pat).then_some(shape)),
        LocalBinding::ParamPart { .. } | LocalBinding::EffectParam { .. } => None,
    }
}

/// The inputs a call passes parameter `idx` of `site`, a product of shape
/// `product`: one for each of its parts.
pub(super) fn product_inputs<'db>(
    db: &'db dyn HirAnalysisDb,
    site: ParamSite<'db>,
    idx: usize,
    product: &Shape<'db>,
) -> impl Iterator<Item = LocalBinding<'db>> {
    product
        .leaves(db)
        .into_iter()
        .zip(0..)
        .map(move |((access, ty), part)| LocalBinding::ParamPart {
            site,
            idx,
            part,
            access,
            ty,
        })
}

/// The bindings of a function's parameters at a mode.
#[derive(Default)]
pub(super) struct FuncParamBindings<'db> {
    /// One per parameter: a product parameter's is the product its body
    /// destructures.
    pub(super) params: Vec<LocalBinding<'db>>,
    /// The inputs a call passes the function: each parameter, or each part
    /// of a product parameter.
    pub(super) inputs: Vec<LocalBinding<'db>>,
    /// The shapes of the product parameters, by site and index.
    pub(super) products: Vec<(ParamSite<'db>, usize, Shape<'db>)>,
}

/// The bindings of `func`'s parameters where it is used at `mode`.
pub(super) fn func_param_bindings<'db>(
    db: &'db dyn HirAnalysisDb,
    func: Func<'db>,
    mode: Option<BorrowKind>,
) -> FuncParamBindings<'db> {
    let arg_tys = func.arg_tys(db);
    let site = ParamSite::Func(func);
    let mut bindings = FuncParamBindings::default();
    for (idx, view) in func.params(db).enumerate() {
        let mut ty = *arg_tys
            .get(idx)
            .map_or(&TyId::invalid(db, InvalidCause::ParseError), |b| {
                b.skip_binder()
            });
        if !ty.is_star_kind(db) {
            ty = TyId::invalid(db, InvalidCause::Other);
        }
        // A shape whose impl is known is the parts it lists (`Self::Step` in
        // an impl).
        let product = view
            .product(db, mode)
            .map(|product| normalize_ty(db, product.clone(), func.scope(), func.assumptions(db)));
        // A product parameter's binding owns the carriers of its parts.
        let param = LocalBinding::Param {
            site,
            idx,
            mode: if product.is_some() {
                FuncParamMode::Own
            } else {
                view.mode_at(db, mode)
            },
            ty,
            is_mut: view.is_mut(db),
        };
        bindings.params.push(param);
        match product {
            Some(product) => {
                bindings
                    .inputs
                    .extend(product_inputs(db, site, idx, &product));
                bindings.products.push((site, idx, product));
            }
            // A spread's inputs are an instance's: those its shape lists.
            None if view.hir(db).is_some_and(FuncParam::is_spread) => {}
            None => bindings.inputs.push(param),
        }
    }
    bindings
}

/// The declaration of parameter `idx` of `site`: a function's, a contract
/// `init`'s or a closure's.
pub(crate) fn hir_param<'db>(
    db: &'db dyn HirAnalysisDb,
    site: ParamSite<'db>,
    idx: usize,
) -> Option<&'db FuncParam<'db>> {
    let params = match site {
        ParamSite::Func(func) => return func.params(db).nth(idx)?.hir(db),
        ParamSite::ContractInit(contract) => contract.init(db)?.params(db),
        ParamSite::Closure(def) => match def.expr.data(db, def.body) {
            Partial::Present(Expr::Closure { params, .. }) => *params,
            _ => return None,
        },
        ParamSite::ClosureEnv(_) | ParamSite::EffectField(_) => return None,
    };
    params.data(db).get(idx)
}

fn effect_param_name<'db>(
    db: &'db dyn HirAnalysisDb,
    site: EffectParamSite<'db>,
    idx: usize,
) -> Option<IdentId<'db>> {
    match site {
        EffectParamSite::Func(func, _) => func.effect_params(db).nth(idx).and_then(|p| p.name(db)),
        EffectParamSite::Const(const_) => const_.effects(db).data(db).get(idx).and_then(|p| p.name),
        EffectParamSite::ModGenerate(_) => None,
        EffectParamSite::Contract(contract) => {
            contract.effects(db).data(db).get(idx).and_then(|p| p.name)
        }
        EffectParamSite::ContractInit { contract } => contract
            .init(db)?
            .effects(db)
            .data(db)
            .get(idx)
            .and_then(|p| p.name),
        EffectParamSite::ContractRecvArm {
            contract,
            recv_idx,
            arm_idx,
        } => contract
            .recv_arm(db, recv_idx as usize, arm_idx as usize)?
            .effects
            .data(db)
            .get(idx)
            .and_then(|p| p.name),
        EffectParamSite::Closure(def) => closure_effect_requirements(db, def)
            .get(idx)
            .map(|requirement| requirement.binding_name),
    }
}

pub(super) fn effect_param_span<'db>(
    db: &'db dyn HirAnalysisDb,
    site: EffectParamSite<'db>,
    idx: usize,
) -> DynLazySpan<'db> {
    match site {
        EffectParamSite::Func(func, _) => func
            .span()
            .effects()
            .param_idx(func.effect_origin(db, idx))
            .into(),
        EffectParamSite::Const(const_) => const_.span().effects().param_idx(idx).into(),
        EffectParamSite::ModGenerate(mod_) => mod_.span().into(),
        EffectParamSite::Contract(contract) => contract.span().effects().param_idx(idx).into(),
        EffectParamSite::ContractInit { contract } => {
            contract.span().init_block().effects().param_idx(idx).into()
        }
        EffectParamSite::ContractRecvArm {
            contract,
            recv_idx,
            arm_idx,
        } => contract
            .span()
            .recv(recv_idx as usize)
            .arms()
            .arm(arm_idx as usize)
            .effects()
            .param_idx(idx)
            .into(),
        EffectParamSite::Closure(def) => def.expr.span(def.body).into(),
    }
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub(crate) struct ProvidedEffect<'db> {
    pub origin: EffectOrigin<'db>,
    pub ty: TyId<'db>,
    pub is_mut: bool,
}

impl<'db> ProvidedEffect<'db> {
    /// The binding the provider is, if it is one.
    pub(super) fn binding(self) -> Option<LocalBinding<'db>> {
        match self.origin {
            EffectOrigin::Param(binding) => Some(binding),
            EffectOrigin::With { binding, .. } => binding,
        }
    }
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub(crate) enum EffectOrigin<'db> {
    /// An effect binding of the body.
    Param(LocalBinding<'db>),
    /// A `with` value, and the binding it names, if it names one.
    With {
        value_expr: ExprId,
        binding: Option<LocalBinding<'db>>,
    },
}

impl<'db> EffectOrigin<'db> {
    /// Where the effect is given: a `with` value or an effect parameter.
    pub(super) fn span(self, db: &'db dyn HirAnalysisDb, body: Body<'db>) -> DynLazySpan<'db> {
        match self {
            Self::Param(binding) => binding.def_span_in_body(db, body),
            Self::With { value_expr, .. } => value_expr.span(body).into(),
        }
    }
}

#[derive(Debug, Clone, PartialEq, Eq, Hash, SalsaValue)]
pub struct ExprProp<'db> {
    pub ty: TyId<'db>,
    /// Whether the place this expression names is writable.
    pub is_mut: bool,
    pub binding: Option<LocalBinding<'db>>,
    pub borrow_provider: Option<AddressSpace>,
    pub path_read_semantics: Option<PathReadSemantics>,
    /// The accesses this expression grants: `Access` for `ref p`/`mut p`,
    /// the instantiated return shape for a projection call. `None` for a
    /// value or a place.
    pub shape: Option<Shape<'db>>,
}

impl<'db> ExprProp<'db> {
    pub(super) fn new(ty: TyId<'db>, is_mut: bool) -> Self {
        Self {
            ty,
            is_mut,
            binding: None,
            borrow_provider: None,
            path_read_semantics: None,
            shape: None,
        }
    }

    pub(super) fn invalid(db: &'db dyn HirAnalysisDb) -> Self {
        Self::new(TyId::invalid(db, InvalidCause::Other), true)
    }

    /// The kind of the single access this expression grants, if it is an
    /// access (`ref p`, `mut p`, or a call to a projection returning
    /// `ref T`/`mut T`).
    pub fn access(&self) -> Option<BorrowKind> {
        match self.shape {
            Some(Shape::Access(kind, _)) => Some(kind),
            _ => None,
        }
    }
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash, SalsaValue)]
pub enum PathReadSemantics {
    ReuseLocal,
    ForwardInterface,
    MaterializeValue,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash, SalsaValue)]
pub enum LocalBinding<'db> {
    Local {
        pat: PatId,
        is_mut: bool,
    },
    Param {
        site: ParamSite<'db>,
        idx: usize,
        mode: FuncParamMode,
        ty: TyId<'db>,
        is_mut: bool,
    },
    /// A part of a product parameter (`_ (i, x): (own usize, ref T)`), which
    /// a call passes as an input of its own: the `part`th leaf of parameter
    /// `idx`'s shape, an `access` of the caller's place, or owned.
    ParamPart {
        site: ParamSite<'db>,
        idx: usize,
        part: u16,
        access: Option<BorrowKind>,
        ty: TyId<'db>,
    },
    EffectParam {
        site: EffectParamSite<'db>,
        idx: usize,
        binding_name: IdentId<'db>,
        provider_idx: u32,
        is_mut: bool,
    },
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash, SalsaValue)]
pub enum PatBindingMode {
    ByValue,
    /// The binding is a named access to a place, open until its last use,
    /// with the effect authority of the place it names (`binding_has_authority`).
    Access {
        kind: BorrowKind,
        authority: bool,
    },
}

/// How a binding refers to its value: an owned value has no access; a view
/// parameter reads the caller's place; `ref`/`mut` bindings and `mut`
/// parameters are accesses of their kind.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash, SalsaValue)]
pub enum BindingAccess {
    View,
    Ref,
    Mut,
}

impl BindingAccess {
    pub fn is_mut(self) -> bool {
        self == Self::Mut
    }
}

pub(crate) fn binding_access<'db>(
    binding: &LocalBinding<'db>,
    pat_mode: impl FnOnce(PatId) -> Option<PatBindingMode>,
) -> Option<BindingAccess> {
    match binding {
        LocalBinding::Local { pat, .. } => match pat_mode(*pat)? {
            PatBindingMode::ByValue => None,
            PatBindingMode::Access {
                kind: BorrowKind::Ref,
                ..
            } => Some(BindingAccess::Ref),
            PatBindingMode::Access {
                kind: BorrowKind::Mut,
                ..
            } => Some(BindingAccess::Mut),
        },
        LocalBinding::Param { mode, .. } => match mode {
            FuncParamMode::View => Some(BindingAccess::View),
            FuncParamMode::Mut => Some(BindingAccess::Mut),
            FuncParamMode::Own => None,
        },
        LocalBinding::ParamPart { access, .. } => access.map(|access| match access {
            BorrowKind::Ref => BindingAccess::Ref,
            BorrowKind::Mut => BindingAccess::Mut,
        }),
        LocalBinding::EffectParam { .. } => None,
    }
}

/// Whether a place rooted in `binding` lies in an effect provider, and so
/// carries its authority: an effect binding, or an access to such a place.
/// A data parameter carries none: its caller's place may be a copy.
pub(crate) fn binding_has_authority<'db>(
    binding: &LocalBinding<'db>,
    pat_mode: impl FnOnce(PatId) -> Option<PatBindingMode>,
) -> bool {
    match binding {
        LocalBinding::EffectParam { .. }
        | LocalBinding::Param {
            site: ParamSite::EffectField(_),
            ..
        } => true,
        LocalBinding::Param { .. } | LocalBinding::ParamPart { .. } => false,
        LocalBinding::Local { pat, .. } => matches!(
            pat_mode(*pat),
            Some(PatBindingMode::Access {
                authority: true,
                ..
            })
        ),
    }
}

impl<'db> LocalBinding<'db> {
    pub(super) fn local(pat: PatId, is_mut: bool) -> Self {
        Self::Local { pat, is_mut }
    }

    pub fn is_mut(&self) -> bool {
        match self {
            LocalBinding::Local { is_mut, .. }
            | LocalBinding::Param { is_mut, .. }
            | LocalBinding::EffectParam { is_mut, .. } => *is_mut,
            LocalBinding::ParamPart { .. } => false,
        }
    }

    pub fn callable_input_origin(self, db: &'db dyn HirAnalysisDb) -> Option<CallableInputOrigin> {
        match self {
            Self::Param {
                site: ParamSite::Func(func),
                idx,
                ..
            } => Some(if func.is_method(db) && idx == 0 {
                CallableInputOrigin::Receiver
            } else {
                CallableInputOrigin::ValueParam(idx)
            }),
            Self::Param {
                site: ParamSite::EffectField(_),
                idx,
                ..
            }
            | Self::EffectParam { idx, .. } => Some(CallableInputOrigin::Effect(idx)),
            // A part is never named: the product it is a part of is what
            // the body reads.
            Self::Local { .. }
            | Self::ParamPart { .. }
            | Self::Param {
                site: ParamSite::ContractInit(_) | ParamSite::Closure(_) | ParamSite::ClosureEnv(_),
                ..
            } => None,
        }
    }

    /// The first parameter of a closure body: the closure value itself, its
    /// environment of captures. The callable trait determines whether the
    /// body's environment is viewed, mutable, or owned.
    pub fn closure_env(
        db: &'db dyn HirAnalysisDb,
        closure: ClosureTy<'db>,
        receiver: FuncParamMode,
    ) -> Self {
        Self::Param {
            site: ParamSite::ClosureEnv(closure.def(db)),
            idx: 0,
            mode: receiver,
            ty: TyId::closure(db, closure),
            is_mut: false,
        }
    }

    pub(crate) fn effect_param(binding: &ResolvedEffectBindingInfo<'db>) -> Self {
        Self::effect(&binding.requirement, binding.provider.provider_idx)
    }

    /// The binding of `requirement`, provided by `provider_idx`. A closure's
    /// effects are mutable bindings whatever its row requires, which its
    /// body's uses decide only once they are all checked.
    pub(crate) fn effect(requirement: &EffectRequirement<'db>, provider_idx: u32) -> Self {
        let site = requirement.binding_site;
        Self::EffectParam {
            site,
            idx: requirement.binding_idx as usize,
            binding_name: requirement.binding_name,
            provider_idx,
            is_mut: requirement.is_mut || matches!(site, EffectParamSite::Closure(_)),
        }
    }

    /// The name written at the binding site, independent of a type-checking environment.
    pub(crate) fn name_in_body(
        &self,
        db: &'db dyn HirAnalysisDb,
        body: Body<'db>,
    ) -> Option<IdentId<'db>> {
        match self {
            Self::Local { pat, .. } => match pat.data(db, body) {
                Partial::Present(Pat::Path(Partial::Present(path), ..)) => path.ident(db).to_opt(),
                _ => None,
            },
            Self::Param { site, idx, .. } | Self::ParamPart { site, idx, .. } => {
                param_name(db, *site, *idx)
            }
            Self::EffectParam { binding_name, .. } => Some(*binding_name),
        }
    }

    pub(super) fn binding_name(&self, env: &TyCheckEnv<'db>) -> IdentId<'db> {
        if let Self::Param {
            site: ParamSite::EffectField(site),
            idx,
            ..
        } = self
            && let Some(binding) = env.semantic_effect_requirement(*site, *idx)
        {
            return binding.binding_name;
        }
        let name = self.name_in_body(env.db, env.body());
        if matches!(self, Self::Local { .. }) {
            name.expect("a local binding has a name")
        } else {
            name.unwrap_or_else(|| IdentId::new(env.db, "_".to_string()))
        }
    }

    pub(super) fn def_span(&self, env: &TyCheckEnv<'db>) -> DynLazySpan<'db> {
        match self {
            LocalBinding::Local { pat, .. } => pat.span(env.body).into(),
            LocalBinding::Param { site, idx, .. } | LocalBinding::ParamPart { site, idx, .. } => {
                param_span(env.db, *site, *idx)
            }
            LocalBinding::EffectParam { site, idx, .. } => effect_param_span(env.db, *site, *idx),
        }
    }

    /// Get the definition span for this binding, given the body and function directly.
    ///
    /// This is used by `TypedBody::expr_binding_def_span` to get the definition
    /// span without needing a full `TyCheckEnv`.
    pub(super) fn def_span_with(
        &self,
        db: &'db dyn HirAnalysisDb,
        body: Body<'db>,
        _func: Func<'db>,
    ) -> DynLazySpan<'db> {
        self.def_span_in_body(db, body)
    }

    /// Get the definition span for this binding given just the body.
    pub(crate) fn def_span_in_body(
        &self,
        db: &'db dyn HirAnalysisDb,
        body: Body<'db>,
    ) -> DynLazySpan<'db> {
        match self {
            LocalBinding::Local { pat, .. } => pat.span(body).into(),
            LocalBinding::Param { site, idx, .. } | LocalBinding::ParamPart { site, idx, .. } => {
                param_span(db, *site, *idx)
            }
            LocalBinding::EffectParam { site, idx, .. } => effect_param_span(db, *site, *idx),
        }
    }
}

pub(super) struct Prober<'db, 'a> {
    finalized: &'a FxHashMap<ClosureDef<'db>, ClosureTy<'db>>,
    fallback: bool,
    finalizing: bool,
    pending: Option<crate::analysis::ty::trait_resolution::PendingReason>,
    table: &'a mut UnificationTable<'db>,
    scope: ScopeId<'db>,
}

impl<'db, 'a> Prober<'db, 'a> {
    pub(super) fn inference(
        table: &'a mut UnificationTable<'db>,
        scope: ScopeId<'db>,
        finalized: &'a FxHashMap<ClosureDef<'db>, ClosureTy<'db>>,
    ) -> Self {
        Self {
            fallback: false,
            ..Self::new(table, scope, finalized)
        }
    }

    pub(super) fn new(
        table: &'a mut UnificationTable<'db>,
        scope: ScopeId<'db>,
        finalized: &'a FxHashMap<ClosureDef<'db>, ClosureTy<'db>>,
    ) -> Self {
        Self {
            finalized,
            fallback: true,
            finalizing: false,
            table,
            scope,
            pending: None,
        }
    }
}

/// The type a string literal of `min_len` bytes takes when nothing else decides
/// it: its inline `String`, or a `DynString` if its fallback says so.
pub(super) fn string_literal_default_ty<'db>(
    db: &'db dyn HirAnalysisDb,
    scope: ScopeId<'db>,
    min_len: usize,
    fallback: StringFallback,
) -> TyId<'db> {
    match fallback {
        StringFallback::Dynamic => resolve_lib_type_path(db, scope, "core::abi::DynString")
            .unwrap_or_else(|| TyId::string_with_len(db, min_len)),
        StringFallback::Fixed => TyId::string_with_len(db, min_len),
    }
}

impl<'db> TyFolder<'db> for Prober<'db, '_> {
    fn fold_ty(&mut self, db: &'db dyn HirAnalysisDb, ty: TyId<'db>) -> TyId<'db> {
        let mut ty = self.table.fold_ty(db, ty);
        // The gate may already fold to unit in a stale copy. Replace the
        // entire closure by definition before folding its completed fields.
        if !self.finalized.is_empty()
            && let TyData::TyBase(crate::analysis::ty::ty_def::TyBase::Closure(closure)) =
                ty.data(db)
            && closure.call_kind(db).captures_open()
            && let Some(&complete) = self.finalized.get(&closure.def(db))
        {
            ty = self.table.fold_ty(db, TyId::closure(db, complete));
        }
        if !self.fallback {
            return if self.finalized.is_empty() || !ty.flags(db).contains(TyFlags::HAS_OPEN_CLOSURE)
            {
                ty
            } else {
                ty.super_fold_with(db, self)
            };
        }
        if let TyData::Invalid(crate::analysis::ty::ty_def::InvalidCause::PendingDependency(
            reason,
            _,
        )) = ty.data(db)
        {
            self.pending.get_or_insert(*reason);
        }
        if let TyData::ConstTy(const_ty) = ty.data(db)
            && let ConstTyData::TyVar(var, len_ty) = const_ty.data(db)
            && let Some(TyVarSort::StringLen { min_len }) = self.table.unbound_sort(var.key)
        {
            let len = const_ty_from_sem_const(db, int_const(db, *len_ty, BigInt::from(min_len)));
            return TyId::const_ty(db, len);
        }
        let TyData::TyVar(var) = ty.data(db) else {
            let folded = ty.super_fold_with(db, self);
            // During inference both sides of unification need the same
            // pending terms. Once the body is complete, keep its decision
            // even if specialization would make a generic read copyable.
            if self.finalizing
                && let Some(closure) = folded.as_closure(db)
                && matches!(closure.call_kind(db), ClosureCallKind::Inferred { .. })
                && let Some(kind) = ClosureCallKind::resolved(db, closure)
            {
                return TyId::closure(
                    db,
                    closure.with_environment(
                        db,
                        closure.captures(db).clone(),
                        kind,
                        closure.effects(db).clone(),
                    ),
                );
            }
            return folded;
        };

        // A variable only `!` has met is `!`.
        if var.sort == TyVarSort::Diverging {
            return TyId::never(db);
        }

        // String type variable fallback.
        if let TyVarSort::String { min_len, fallback } = var.sort {
            string_literal_default_ty(db, self.scope, min_len, fallback)
        } else {
            ty.super_fold_with(db, self)
        }
    }
}
#[derive(Debug, Clone)]
pub(super) struct PendingMethod<'db> {
    pub expr: crate::core::hir_def::ExprId,
    pub recv_ty: TyId<'db>,
    pub method_name: crate::core::hir_def::IdentId<'db>,
    pub candidates: Vec<PendingMethodCandidate<'db>>,
    pub span: DynLazySpan<'db>,
    pub site: CallSite<'db>,
}

/// A call or loop whose callee has a row inference can't yet expand, such as
/// one of `S<P>` with `P` an open string literal. Its effects resolve once
/// the row's instance is known, at its call site.
#[derive(Debug, Clone)]
pub(super) struct PendingEffects<'db> {
    pub target: PendingEffectsTarget,
    pub site: CallSite<'db>,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub(super) enum PendingEffectsTarget {
    Call(ExprId),
    Loop(StmtId),
}

pub(super) struct CallContext<'db> {
    scope: ScopeId<'db>,
    arguments: Option<DeferredArguments<'db>>,
    dispatch_owner: Option<ExprId>,
}

/// A deferred call resolves names and effects where it was written.
#[derive(Debug, Clone)]
pub(super) struct CallSite<'db> {
    pub scope: ScopeId<'db>,
    region: CallRegion<'db>,
    frames: Vec<keyed_effect_env::EffectFrame<'db>>,
    arguments: Option<DeferredArguments<'db>>,
}

/// Lexical work can infer effects only while its closure is active.
/// Dispatch that still checks part of the body retains the environment
/// until the last such obligation finishes, including nested arguments.
#[derive(Debug, Clone, Copy)]
enum CallRegion<'db> {
    Body,
    Lexical(ClosureDef<'db>),
    Extending(ClosureDef<'db>),
}

impl<'db> CallSite<'db> {
    fn closure(&self) -> Option<ClosureDef<'db>> {
        match self.region {
            CallRegion::Body => None,
            CallRegion::Lexical(def) | CallRegion::Extending(def) => Some(def),
        }
    }

    fn extension(&self) -> Option<ExprId> {
        match self.region {
            CallRegion::Extending(def) => Some(def.expr),
            _ => None,
        }
    }
}

/// Contextual argument checking uses the names visible at the original call.
#[derive(Debug, Clone)]
struct DeferredArguments<'db> {
    scopes: Vec<BlockEnv<'db>>,
}

#[derive(Debug, Clone, Copy)]
pub(super) struct PendingMethodCandidate<'db> {
    pub refinements: Option<crate::analysis::ty::canonical::KindRefinements<'db>>,
    pub inst: TraitInstId<'db>,
    pub method: Func<'db>,
    pub needs_confirmation: bool,
    pub pending: Option<crate::analysis::ty::trait_resolution::PendingReason>,
    /// Its `Self` is an open string literal: it fits only a type that
    /// implements the trait.
    pub literal_self: bool,
}

/// `-inner`, at `expr`, on an integer whose type is not yet known.
#[derive(Debug, Clone, Copy)]
pub(super) struct PendingNegation {
    pub expr: ExprId,
    pub inner: ExprId,
}

/// The failure branch of `?` must fit the lexical result, even if that
/// result is still inferred from the tail of the enclosing closure.
#[derive(Debug, Clone, Copy)]
pub(super) struct TryExit<'db> {
    pub expr: ExprId,
    pub scope: ScopeId<'db>,
    pub kind: SumKind,
    pub plan: super::TryPlan,
    pub operand: TyId<'db>,
    pub result: TyId<'db>,
}

#[derive(Debug, Clone)]
pub(super) enum DeferredTask<'db> {
    TryExit(TryExit<'db>),
    Obligation(TraitObligation<'db>),
    Method(PendingMethod<'db>),
    ClosureCall { expr: ExprId, site: CallSite<'db> },
    Effects(PendingEffects<'db>),
    Negation(PendingNegation),
    TypeEquality(TypeEquality<'db>),
}

impl<'db> DeferredTask<'db> {
    /// Selection, invocation and provider resolution are successive
    /// prerequisites of one call. Each must run in its saved context.
    fn call_site(&self) -> Option<&CallSite<'db>> {
        match self {
            Self::Method(pending) => Some(&pending.site),
            Self::ClosureCall { site, .. } => Some(site),
            Self::Effects(pending) => Some(&pending.site),
            Self::TryExit(_) | Self::Obligation(_) | Self::Negation(_) | Self::TypeEquality(_) => {
                None
            }
        }
    }
}

#[derive(Debug, Clone)]
pub(super) struct TypeEquality<'db> {
    pub actual: TyId<'db>,
    pub expected: TyId<'db>,
    pub span: DynLazySpan<'db>,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(super) enum TraitObligationOrigin<'db> {
    CallConstraint {
        call_expr: ExprId,
        callable_def: CallableDef<'db>,
        constraint_idx: usize,
    },
    GenericConfirmation,
}

#[derive(Debug, Clone)]
pub(super) struct TraitObligation<'db> {
    pub goal: TraitInstId<'db>,
    pub origin: TraitObligationOrigin<'db>,
    pub span: DynLazySpan<'db>,
}

impl<'db> TyCheckEnv<'db> {}
