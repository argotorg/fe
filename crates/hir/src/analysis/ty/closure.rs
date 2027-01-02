//! Builtin implementations of the core callable traits for closures and
//! function items.
//!
//! A callable value implements `FnOnce<A>` of `core::functional`,
//! where `A` is the shape of its own parameter list, without HIR `impl`
//! items. Reusable values also implement `Fn<A>` and `FnMut<A>`. `Out`
//! is the result and `E` the effects a call runs. The trait solver,
//! normalizer, method selection and callee resolution derive the
//! relationship from here.

use crate::hir_def::ModeMarker;
use common::indexmap::IndexMap;
use cranelift_entity::EntityRef;
use salsa::SalsaValue;

use super::{
    binder::Binder,
    corelib::resolve_core_trait,
    disposal::ty_discard_status,
    effects::rows::RowComponent,
    shape::Shape,
    trait_def::{AssocBinding, ImplementorId, ImplementorOrigin, TraitInstId},
    trait_resolution::PredicateListId,
    ty_check::{BodyOwner, EffectParamSite, infer_body},
    ty_def::{
        ClosureCallKind, ClosureDef, ClosureTy, PendingCaptureRead, TyBase, TyData, TyId, TyVarSort,
    },
};
use crate::{
    analysis::HirAnalysisDb,
    core::semantic::EffectRequirement,
    hir_def::{
        Body, CallableDef, Cond, CondId, Expr, ExprId, Func, IdentId, Partial, Stmt, StmtId, Trait,
        params::FuncParamMode, scope_graph::ScopeId,
    },
};

/// A core callable trait, identified by its canonical Fe declaration.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(crate) enum CallableTrait {
    Fn,
    FnMut,
    FnOnce,
}

impl CallableTrait {
    pub(crate) fn of<'db>(db: &'db dyn HirAnalysisDb, trait_: Trait<'db>) -> Option<Self> {
        let this = match trait_.name(db).to_opt()?.data(db).as_str() {
            "Fn" => Self::Fn,
            "FnMut" => Self::FnMut,
            "FnOnce" => Self::FnOnce,
            _ => return None,
        };
        (this.trait_(db, trait_.scope()) == Some(trait_)).then_some(this)
    }

    pub(crate) fn name(self) -> &'static str {
        match self {
            Self::Fn => "Fn",
            Self::FnMut => "FnMut",
            Self::FnOnce => "FnOnce",
        }
    }

    pub(crate) fn trait_<'db>(
        self,
        db: &'db dyn HirAnalysisDb,
        scope: ScopeId<'db>,
    ) -> Option<Trait<'db>> {
        resolve_core_trait(db, scope, &["functional", self.name()])
    }

    pub(crate) fn method(self) -> &'static str {
        match self {
            Self::Fn => "call",
            Self::FnMut => "call_mut",
            Self::FnOnce => "call_once",
        }
    }

    fn receiver(self) -> FuncParamMode {
        match self {
            Self::Fn => FuncParamMode::View,
            Self::FnMut => FuncParamMode::Mut,
            Self::FnOnce => FuncParamMode::Own,
        }
    }
}

impl<'db> ClosureCallKind<'db> {
    pub(crate) fn classify(
        db: &'db dyn HirAnalysisDb,
        scope: ScopeId<'db>,
        assumptions: PredicateListId<'db>,
        captures: &[TyId<'db>],
        values: impl Iterator<Item = (ExprId, TyId<'db>)>,
        deferred: Vec<(ExprId, TyId<'db>, TyId<'db>)>,
    ) -> Self {
        let mut reads = Vec::new();
        for (site, ty) in values {
            match copy_status(db, scope, assumptions, ty) {
                Some(true) => {}
                Some(false) => return Self::Moves(site),
                None => reads.push(PendingCaptureRead {
                    site,
                    ty,
                    shape: None,
                    copy: None,
                }),
            }
        }
        reads.extend(
            deferred
                .into_iter()
                .map(|(site, ty, shape)| PendingCaptureRead {
                    site,
                    ty,
                    shape: Some(shape),
                    copy: copy_status(db, scope, assumptions, ty),
                }),
        );

        let mut requires_owned = false;
        let mut pending_disposal = Vec::new();
        for (index, &ty) in captures.iter().enumerate() {
            match capture_disposal(db, scope, assumptions, ty) {
                Some(true) => {}
                Some(false) => requires_owned = true,
                None => pending_disposal.push(index),
            }
        }
        if !reads.is_empty() || !pending_disposal.is_empty() {
            Self::Inferred {
                captures_open: None,
                assumptions,
                reads,
                pending_disposal,
                requires_owned,
            }
        } else if requires_owned {
            Self::Once
        } else {
            Self::Reusable
        }
    }

    pub(crate) fn captures_open(&self) -> bool {
        matches!(
            self,
            Self::Inferred {
                captures_open: Some(_),
                ..
            }
        )
    }

    pub(super) fn pending_types(&self) -> impl Iterator<Item = TyId<'db>> + '_ {
        let (open, reads) = match self {
            Self::Inferred {
                captures_open,
                reads,
                ..
            } => (*captures_open, reads.as_slice()),
            Self::Once | Self::Moves(_) | Self::Reusable => (None, &[][..]),
        };
        open.into_iter().chain(
            reads
                .iter()
                .flat_map(|read| [Some(read.ty), read.shape].into_iter().flatten()),
        )
    }

    pub(crate) fn resolved(db: &'db dyn HirAnalysisDb, closure: ClosureTy<'db>) -> Option<Self> {
        let kind = closure.call_kind(db);
        if kind.captures_open() {
            return None;
        }
        let Self::Inferred {
            assumptions,
            reads,
            pending_disposal,
            requires_owned,
            ..
        } = kind
        else {
            return Some(kind.clone());
        };

        let scope = closure.def(db).body.scope();
        let mut pending = false;
        for &PendingCaptureRead {
            site,
            ty,
            shape,
            copy,
        } in reads
        {
            if let Some(shape) = shape {
                match shape.as_shape_part(db).param_mode() {
                    Some(FuncParamMode::View | FuncParamMode::Mut) => continue,
                    Some(FuncParamMode::Own) => {}
                    None => {
                        pending = true;
                        continue;
                    }
                }
            }
            match copy.or_else(|| copy_status(db, scope, *assumptions, ty)) {
                Some(true) => {}
                Some(false) => return Some(Self::Moves(site)),
                None => pending = true,
            }
        }

        let mut requires_owned = *requires_owned;
        for &index in pending_disposal {
            let ty = closure.captures(db)[index];
            match capture_disposal(db, scope, *assumptions, ty) {
                Some(true) => {}
                Some(false) => requires_owned = true,
                None => pending = true,
            }
        }
        if pending {
            None
        } else if requires_owned {
            Some(Self::Once)
        } else {
            Some(Self::Reusable)
        }
    }
}

fn copy_status<'db>(
    db: &'db dyn HirAnalysisDb,
    scope: ScopeId<'db>,
    assumptions: PredicateListId<'db>,
    ty: TyId<'db>,
) -> Option<bool> {
    if ty.is_integral_var(db) {
        return Some(true);
    }
    (!(ty.has_var(db) || ty.has_pending(db))).then(|| super::ty_is_copy(db, scope, ty, assumptions))
}

fn capture_disposal<'db>(
    db: &'db dyn HirAnalysisDb,
    scope: ScopeId<'db>,
    assumptions: PredicateListId<'db>,
    ty: TyId<'db>,
) -> Option<bool> {
    if literal_capture(db, ty) {
        return Some(true);
    }
    (!(ty.has_var(db) || ty.has_pending(db)))
        .then(|| !ty_discard_status(db, scope, assumptions, ty).may_be_linear())
}

// Inference variables for literals range only over disposable types. This
// also covers inline strings whose length is still being inferred.
fn literal_capture<'db>(db: &'db dyn HirAnalysisDb, ty: TyId<'db>) -> bool {
    ty.is_string(db)
        || matches!(
            ty.data(db),
            TyData::TyVar(var)
                if matches!(var.sort, TyVarSort::Integral | TyVarSort::String { .. })
        )
}

/// The parameters an instance of a callable trait takes: those its shape
/// argument lists, unless that is no parameter list yet.
pub(crate) fn callable_params<'db>(
    db: &'db dyn HirAnalysisDb,
    inst: TraitInstId<'db>,
) -> Option<Vec<Shape<'db>>> {
    inst.args(db).get(1)?.as_params_shape(db)
}

/// A type whose values implement the callable traits of their parameter
/// list: a closure, or a function item. A variant constructor, an
/// `unsafe fn` and a projection are not callable values: a variant is made
/// rather than called, an `unsafe fn` may only be called in an `unsafe`
/// context, and a projection grants accesses rather than returning a value.
/// Nor is a function with a spread, or a variadic one, whose extra
/// arguments no parameter list has.
#[derive(Debug, Clone, Copy)]
pub(crate) enum CallableValue<'db> {
    Closure(ClosureTy<'db>),
    /// A function item with its generic arguments.
    Func(Func<'db>, &'db [TyId<'db>]),
}

impl<'db> CallableValue<'db> {
    pub(crate) fn of(db: &'db dyn HirAnalysisDb, ty: TyId<'db>) -> Option<Self> {
        if let Some(closure) = ty.as_closure(db) {
            return Some(Self::Closure(closure));
        }
        let (base, args) = ty.decompose_ty_app(db);
        let TyData::TyBase(TyBase::Func(CallableDef::Func(func))) = base.data(db) else {
            return None;
        };
        (!func.is_unsafe(db)
            && !func.is_projection(db)
            && !func.is_raw_place(db)
            && !func.is_maybe_mut(db)
            && !func.is_variadic(db)
            && CallableDef::Func(*func).spread(db).is_none())
        .then_some(Self::Func(*func, args))
    }

    /// The shape of each of the value's parameters.
    fn params(self, db: &'db dyn HirAnalysisDb) -> Vec<Shape<'db>> {
        match self {
            Self::Closure(closure) => closure.params(db).clone(),
            Self::Func(func, args) => CallableDef::Func(func)
                .param_shapes(db, None)
                .0
                .into_iter()
                .map(|shape| shape.instantiate(db, args))
                .collect(),
        }
    }

    fn ret_ty(self, db: &'db dyn HirAnalysisDb) -> TyId<'db> {
        match self {
            Self::Closure(closure) => closure.ret_ty(db),
            Self::Func(func, args) => CallableDef::Func(func).ret_ty(db).instantiate(db, args),
        }
    }

    fn scope(self, db: &'db dyn HirAnalysisDb) -> ScopeId<'db> {
        match self {
            Self::Closure(closure) => closure.def(db).body.scope(),
            Self::Func(func, _) => func.scope(),
        }
    }

    /// The effects a call runs, the callable trait's row `E`: those a
    /// closure's body uses, or a function's own effects.
    /// Even a known `FnOnce` can still be inferring its body's effects.
    pub(crate) fn effects(self, db: &'db dyn HirAnalysisDb) -> Option<Vec<RowComponent<'db>>> {
        Some(match self {
            Self::Closure(closure) if closure.call_kind(db).captures_open() => return None,
            Self::Closure(closure) => closure.effects(db).clone(),
            // A `mut?` function is no callable value.
            Self::Func(func, args) => func
                .effect_requirements(db, None)
                .iter()
                .map(|requirement| RowComponent {
                    name: requirement.binding_name,
                    key: Binder::bind(func.into(), requirement.key.clone()).instantiate(db, args),
                    is_mut: requirement.is_mut,
                    key_syntax: requirement.binding_ty,
                })
                .collect(),
        })
    }

    /// Whether this value supports the trait, if capture inference has settled.
    pub(crate) fn eligibility(
        self,
        db: &'db dyn HirAnalysisDb,
        callable: CallableTrait,
    ) -> Option<bool> {
        match (self, callable) {
            (_, CallableTrait::FnOnce) | (Self::Func(..), _) => Some(true),
            (Self::Closure(closure), _) => ClosureCallKind::resolved(db, closure)
                .map(|kind| matches!(kind, ClosureCallKind::Reusable)),
        }
    }

    pub(crate) fn supports(self, db: &'db dyn HirAnalysisDb, callable: CallableTrait) -> bool {
        self.eligibility(db, callable) == Some(true)
    }

    /// The instance of `trait_` the value implements, if `trait_` is a
    /// callable trait: the shape of its parameter list, and its result as
    /// `Out`.
    fn callable_inst(
        self,
        db: &'db dyn HirAnalysisDb,
        self_ty: TyId<'db>,
        trait_: Trait<'db>,
    ) -> Option<TraitInstId<'db>> {
        if !self.supports(db, CallableTrait::of(db, trait_)?) {
            return None;
        }
        Some(self.callable_shape(db, self_ty, trait_))
    }

    fn callable_shape(
        self,
        db: &'db dyn HirAnalysisDb,
        self_ty: TyId<'db>,
        trait_: Trait<'db>,
    ) -> TraitInstId<'db> {
        TraitInstId::new(
            db,
            trait_,
            vec![self_ty, TyId::params_shape(db, &self.params(db))],
            IndexMap::from_iter([(AssocBinding::of(out_ident(db)), self.ret_ty(db))]),
            ModeMarker::None,
        )
    }
}

/// The instance of `goal`'s callable trait a function item, `goal`'s self
/// type, implements: its own shape, which its type does not print.
pub(crate) fn func_item_callable_inst<'db>(
    db: &'db dyn HirAnalysisDb,
    goal: TraitInstId<'db>,
) -> Option<TraitInstId<'db>> {
    let self_ty = goal.self_ty(db);
    let value @ CallableValue::Func(..) = CallableValue::of(db, self_ty)? else {
        return None;
    };
    value.callable_inst(db, self_ty, goal.def(db))
}

/// Candidate callable trait instances for method lookup. A pending capture
/// supplies the signature while the trait obligation waits for eligibility.
pub(crate) fn callable_method_candidates<'db>(
    db: &'db dyn HirAnalysisDb,
    ty: TyId<'db>,
) -> Vec<TraitInstId<'db>> {
    let Some(value) = CallableValue::of(db, ty) else {
        return Vec::new();
    };
    [
        CallableTrait::Fn,
        CallableTrait::FnMut,
        CallableTrait::FnOnce,
    ]
    .into_iter()
    .filter_map(|callable| {
        let trait_ = callable.trait_(db, value.scope(db))?;
        (value.eligibility(db, callable) != Some(false))
            .then(|| value.callable_shape(db, ty, trait_))
    })
    .collect()
}

/// The builtin implementor of `goal` when its self type is a callable value
/// and its trait a callable trait. The solver unifies the shapes.
pub(crate) fn callable_implementor<'db>(
    db: &'db dyn HirAnalysisDb,
    goal: TraitInstId<'db>,
) -> Option<ImplementorId<'db>> {
    let self_ty = goal.self_ty(db);
    let value = CallableValue::of(db, self_ty)?;
    let inst = value.callable_inst(db, self_ty, goal.def(db))?;
    Some(ImplementorId::new(
        db,
        TraitInstId::new_simple(db, inst.def(db), inst.args(db).clone()),
        Vec::new(),
        IndexMap::from_iter([(out_ident(db), value.ret_ty(db))]),
        ImplementorOrigin::Callable,
    ))
}

/// Functions and type values are unconditionally Copy. A closure must be
/// reusable and have Copy captures.
pub(crate) fn structural_copy_implementor<'db>(
    db: &'db dyn HirAnalysisDb,
    goal: TraitInstId<'db>,
) -> Option<(ImplementorId<'db>, Vec<TraitInstId<'db>>)> {
    let copy_trait = resolve_core_trait(db, goal.def(db).scope(), &["marker", "Copy"])?;
    if goal.def(db) != copy_trait {
        return None;
    }
    let components = match CallableValue::of(db, goal.self_ty(db)) {
        Some(CallableValue::Func(..)) => Vec::new(),
        None if goal.self_ty(db).is_type_val(db).is_some() => Vec::new(),
        Some(value @ CallableValue::Closure(closure)) if value.supports(db, CallableTrait::Fn) => {
            closure
                .captures(db)
                .iter()
                .copied()
                .map(|capture_ty| TraitInstId::new_simple(db, copy_trait, vec![capture_ty]))
                .collect()
        }
        _ => return None,
    };
    let implementor = ImplementorId::new(
        db,
        goal,
        Vec::new(),
        IndexMap::new(),
        ImplementorOrigin::Structural,
    );
    Some((implementor, components))
}

/// `Out` of the callable trait `trait_` at the shape `shape` for the
/// callable value `self_ty`, unless the shape lists parameters of other
/// modes than the value's.
pub(crate) fn callable_out_ty<'db>(
    db: &'db dyn HirAnalysisDb,
    self_ty: TyId<'db>,
    trait_: Trait<'db>,
    shape: TyId<'db>,
    name: IdentId<'db>,
) -> Option<TyId<'db>> {
    let value = CallableValue::of(db, self_ty)?;
    if !value.supports(db, CallableTrait::of(db, trait_)?) {
        return None;
    }
    let params = value.params(db);
    let same_modes = shape.as_params_shape(db).is_none_or(|listed| {
        listed.len() == params.len()
            && listed
                .iter()
                .zip(&params)
                .all(|(listed, param)| listed.same_modes(db, param))
    });
    (name == out_ident(db) && same_modes).then(|| value.ret_ty(db))
}

pub(crate) fn out_ident<'db>(db: &'db dyn HirAnalysisDb) -> IdentId<'db> {
    IdentId::new(db, "Out".to_string())
}

/// The innermost closure whose body each expression and statement of a body
/// is part of; `None` for the item body itself. A closure expression is part
/// of the region it appears in. Loop exits target the innermost loop body
/// in that region, independently of when its expressions are checked.
#[derive(Debug, Clone, PartialEq, Eq, SalsaValue)]
pub(crate) struct ClosureRegions {
    exprs: Vec<Option<ExprId>>,
    stmts: Vec<Option<ExprId>>,
    loop_targets: Vec<Option<StmtId>>,
    broken: Vec<bool>,
}

impl ClosureRegions {
    pub(crate) fn expr(&self, expr: ExprId) -> Option<ExprId> {
        self.exprs[expr.index()]
    }

    pub(crate) fn stmt(&self, stmt: StmtId) -> Option<ExprId> {
        self.stmts[stmt.index()]
    }

    pub(crate) fn loop_target(&self, stmt: StmtId) -> Option<StmtId> {
        self.loop_targets[stmt.index()]
    }

    pub(crate) fn has_break(&self, stmt: StmtId) -> bool {
        self.broken[stmt.index()]
    }
}

#[salsa::tracked(returns(ref))]
pub(crate) fn closure_regions<'db>(db: &'db dyn HirAnalysisDb, body: Body<'db>) -> ClosureRegions {
    let mut walk = RegionWalk {
        db,
        body,
        current_loop: None,
        regions: ClosureRegions {
            exprs: vec![None; body.exprs(db).len()],
            stmts: vec![None; body.stmts(db).len()],
            loop_targets: vec![None; body.stmts(db).len()],
            broken: vec![false; body.stmts(db).len()],
        },
    };
    walk.expr(body.expr(db), None);
    walk.regions
}

struct RegionWalk<'db> {
    db: &'db dyn HirAnalysisDb,
    body: Body<'db>,
    regions: ClosureRegions,
    current_loop: Option<StmtId>,
}

impl<'db> RegionWalk<'db> {
    fn nested_body(&mut self, expr: ExprId, region: Option<ExprId>, target: Option<StmtId>) {
        let outer = std::mem::replace(&mut self.current_loop, target);
        self.expr(expr, region);
        self.current_loop = outer;
    }

    fn expr(&mut self, expr: ExprId, region: Option<ExprId>) {
        self.regions.exprs[expr.index()] = region;
        let Partial::Present(data) = expr.data(self.db, self.body) else {
            return;
        };
        match data {
            Expr::Closure { body, .. } => self.nested_body(*body, Some(expr), None),
            Expr::Lit(_) | Expr::Path(_) | Expr::UnsupportedMacroCall => {}
            Expr::Block(stmts, _) => stmts.iter().for_each(|&stmt| self.stmt(stmt, region)),
            Expr::Bin(lhs, rhs, _) | Expr::Assign(lhs, rhs) | Expr::AugAssign(lhs, rhs, _) => {
                self.expr(*lhs, region);
                self.expr(*rhs, region);
            }
            Expr::Un(inner, _)
            | Expr::Cast(inner, _)
            | Expr::Try(inner)
            | Expr::Field(inner, _)
            | Expr::ArrayRep(inner, _) => self.expr(*inner, region),
            Expr::Call(callee, args) => {
                self.expr(*callee, region);
                args.iter().for_each(|arg| self.expr(arg.expr, region));
            }
            Expr::MethodCall(receiver, _, _, args) => {
                self.expr(*receiver, region);
                args.iter().for_each(|arg| self.expr(arg.expr, region));
            }
            Expr::Assert(args) => args.iter().for_each(|arg| self.expr(arg.expr, region)),
            Expr::RecordInit(_, fields) => fields
                .iter()
                .for_each(|field| self.expr(field.expr, region)),
            Expr::Tuple(elems) | Expr::Array(elems) => {
                elems.iter().for_each(|&elem| self.expr(elem, region))
            }
            Expr::If(cond, then, else_) => {
                self.cond(*cond, region);
                self.expr(*then, region);
                if let Some(else_) = else_ {
                    self.expr(*else_, region);
                }
            }
            Expr::Match(scrutinee, arms) => {
                self.expr(*scrutinee, region);
                if let Partial::Present(arms) = arms {
                    arms.iter().for_each(|arm| self.expr(arm.body, region));
                }
            }
            Expr::With(bindings, body) => {
                bindings
                    .iter()
                    .for_each(|binding| self.expr(binding.value, region));
                self.expr(*body, region);
            }
            Expr::ItemQuote { holes, .. } => {
                holes.iter().for_each(|(hole, _)| self.expr(*hole, region));
            }
        }
    }

    fn stmt(&mut self, stmt: StmtId, region: Option<ExprId>) {
        self.regions.stmts[stmt.index()] = region;
        let Partial::Present(data) = stmt.data(self.db, self.body) else {
            return;
        };
        match data {
            Stmt::Let(_, _, init, else_) => {
                for expr in init.iter().chain(else_) {
                    self.expr(*expr, region);
                }
            }
            Stmt::For(_, iterable, body, _) => {
                self.expr(*iterable, region);
                self.nested_body(*body, region, Some(stmt));
            }
            Stmt::While(cond, body) => {
                self.cond(*cond, region);
                self.nested_body(*body, region, Some(stmt));
            }
            Stmt::Return(expr) => {
                if let Some(expr) = expr {
                    self.expr(*expr, region);
                }
            }
            Stmt::Yield(expr) | Stmt::Expr(expr) => self.expr(*expr, region),
            Stmt::Loop(body) => self.nested_body(*body, region, Some(stmt)),
            Stmt::Continue | Stmt::Break => {
                self.regions.loop_targets[stmt.index()] = self.current_loop;
                if let Some(target) = self.current_loop
                    && matches!(data, Stmt::Break)
                {
                    self.regions.broken[target.index()] = true;
                }
            }
        }
    }

    fn cond(&mut self, cond: CondId, region: Option<ExprId>) {
        let Partial::Present(data) = cond.data(self.db, self.body) else {
            return;
        };
        match data {
            Cond::Expr(expr) | Cond::Let(_, expr) => self.expr(*expr, region),
            Cond::Bin(lhs, rhs, _) => {
                self.cond(*lhs, region);
                self.cond(*rhs, region);
            }
        }
    }
}

/// The closure whose body a call of `func`, a method of the callable trait
/// instance `inst`, runs, as typed in its parent's generic body, with the
/// receiver mode of that body.
pub(crate) fn callee_closure<'db>(
    db: &'db dyn HirAnalysisDb,
    func: Func<'db>,
    inst: TraitInstId<'db>,
) -> Option<(ClosureTy<'db>, FuncParamMode)> {
    let closure = inst.self_ty(db).as_closure(db)?;
    let callable = CallableTrait::of(db, inst.def(db))?;
    (func.name(db).to_opt()?.data(db) == callable.method()
        && CallableValue::Closure(closure).supports(db, callable))
    .then_some((closure, callable.receiver()))
}

/// The function item whose function a call of `func`, a method of the
/// callable trait instance `inst`, runs.
pub(crate) fn callee_function_item<'db>(
    db: &'db dyn HirAnalysisDb,
    func: Func<'db>,
    inst: TraitInstId<'db>,
) -> Option<TyId<'db>> {
    let item = inst.self_ty(db);
    let CallableValue::Func(..) = CallableValue::of(db, item)? else {
        return None;
    };
    let callable = CallableTrait::of(db, inst.def(db))?;
    (func.name(db).to_opt()?.data(db) == callable.method()).then_some(item)
}

/// `closure` as its parent's typed body has it, generic over the parent's
/// parameters: the type a closure body's owner names, whose instances take
/// the parent's arguments from the closure type they are called on.
pub(crate) fn closure_template_ty<'db>(
    db: &'db dyn HirAnalysisDb,
    closure: ClosureTy<'db>,
) -> ClosureTy<'db> {
    parent_closure_ty(db, closure.def(db)).unwrap_or(closure)
}

fn parent_closure_ty<'db>(
    db: &'db dyn HirAnalysisDb,
    def: ClosureDef<'db>,
) -> Option<ClosureTy<'db>> {
    let parent = BodyOwner::closure_parent(db, def)?;
    infer_body(db, parent)
        .1
        .expr_ty(db, def.expr)
        .as_closure(db)
}

/// The effect requirements of the body of the closure at `def`: its row,
/// numbered in order.
pub(crate) fn closure_effect_requirements<'db>(
    db: &'db dyn HirAnalysisDb,
    def: ClosureDef<'db>,
) -> Vec<EffectRequirement<'db>> {
    let Some(closure) = parent_closure_ty(db, def) else {
        return Vec::new();
    };
    closure
        .effects(db)
        .iter()
        .enumerate()
        .map(|(idx, component)| EffectRequirement {
            binding_name: component.name,
            key: component.key.clone(),
            is_mut: component.is_mut,
            binding_site: EffectParamSite::Closure(def),
            binding_idx: idx as u32,
            binding_ty: component.key_syntax,
        })
        .collect()
}
