//! Declaration-owned generic defaults and their application-site instantiation.

use salsa::SalsaValue;

use super::{
    binder::Binder,
    const_ty::{
        ConstBodyLowering, ConstCanonEnv, ConstCanonMode, ConstCaptureEnv, ConstTyData, ConstTyId,
        LoweringContext, UnevaluatedConstPolicy, canonicalize_ty_for_mode,
    },
    diagnostics::{TyDiagCollection, TyLowerDiag},
    shape::Shape,
    subst::ParameterSubst,
    trait_def::TraitInstId,
    trait_resolution::{PredicateListId, constraint::collect_candidate_constraints},
    ty_check::{
        BodyOwner, ConstRef, TypeDefaultConstSlots, TypedBody, ValuePathRef,
        check_generic_default_body_types, diags_allow_evaluation, expression_const_bodies,
        infer_body, trait_ref_const_args, written_type_const_args,
    },
    ty_def::{
        ArgumentFailure, ArgumentFailureOrigin, BorrowKind, InvalidCause, Kind, PrimTy, TyBase,
        TyData, TyFlags, TyId, TyParam,
    },
    ty_error::{check_written_ty, emit_invalid_ty_error, first_invalid_ty_cause},
    ty_lower::{
        CompleteSubst, GenericParamTypeSet, ParamBasis, ParamDomainId, ParamKey, ParamSchemaId,
        SourceParamIndex, SubstError, collect_generic_params, lower_hir_ty_with_resolutions,
        param_schema,
    },
    visitor::{TyVisitable, TyVisitor, walk_const_ty, walk_ty},
};

use crate::{
    analysis::{
        HirAnalysisDb,
        name_resolution::{
            EarlyNameQueryId, NameResKind, QueryDirective, TypePosition, resolve_query,
        },
    },
    hir_def::{
        Body, Expr, ExprId, GenericParam, GenericParamOwner, IdentId, ItemKind, Partial, Pat,
        PatId, PathId, Stmt, TraitRefId, TypeId, scope_graph::ScopeId,
    },
    semantic::trait_self_predicate,
    span::{item::LazyBodySpan, path::LazyPathSpan, types::LazyTySpan},
    visitor::{
        Visitor, VisitorCtxt,
        prelude::{LazyExprSpan, LazyItemSpan, LazyPatSpan, LazyTraitRefSpan},
        walk_body, walk_expr, walk_pat, walk_path, walk_trait_ref, walk_type,
    },
};
use rustc_hash::{FxHashMap, FxHashSet};

/// Unelaborated declaration predicates. No caller or effect-provider predicates
/// are allowed to influence name resolution within a default.
pub(crate) fn default_assumptions<'db>(
    db: &'db dyn HirAnalysisDb,
    owner: GenericParamOwner<'db>,
) -> PredicateListId<'db> {
    let declared = collect_candidate_constraints(db, owner).instantiate_identity();
    let trait_ = match owner {
        GenericParamOwner::Trait(trait_) => Some(trait_),
        GenericParamOwner::Func(func) => match func.scope().parent_item(db) {
            Some(ItemKind::Trait(trait_)) => Some(trait_),
            _ => None,
        },
        _ => None,
    };
    trait_.map_or(declared, |trait_| {
        declared.merge(
            db,
            PredicateListId::new(db, vec![trait_self_predicate(db, trait_)]),
        )
    })
}

#[derive(Debug, Clone, PartialEq, Eq, Hash, SalsaValue)]
pub(crate) enum GenericDefault<'db> {
    Type {
        ty: Binder<'db, TyId<'db>>,
        formed_types: Binder<'db, Vec<TyId<'db>>>,
    },
    Const {
        value: Body<'db>,
        expected: Binder<'db, TyId<'db>>,
    },
}

#[salsa::interned]
#[derive(Debug)]
pub(crate) struct DefaultLowerError<'db> {
    pub cause: InvalidCause<'db>,
    #[returns(copy)]
    pub forward_ref: Option<IdentId<'db>>,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash, SalsaValue)]
pub(crate) struct DefaultDiagnosticOwner<'db> {
    pub(crate) owner: GenericParamOwner<'db>,
    pub(crate) param: SourceParamIndex,
}

/// `Checked` certifies declaration-owned name and type checking; deferred
/// execution remains in the template's const nodes or in types reached at
/// concrete demand. `Invalid` has a declaration diagnostic owned by the
/// `(owner, param)` query key.
#[derive(Debug, Clone, PartialEq, Eq, Hash, SalsaValue)]
pub(crate) enum DefaultValidation<'db> {
    Checked(GenericDefault<'db>),
    Invalid(DefaultLowerError<'db>),
}

/// Structural discovery uses `generic_default`; consumers requiring a checked
/// declaration use this result. Const execution remains an application or
/// declaration-diagnostic obligation, never a prerequisite for shape discovery.
#[salsa::tracked]
pub(crate) fn checked_generic_default<'db>(
    db: &'db dyn HirAnalysisDb,
    owner: GenericParamOwner<'db>,
    param_idx: SourceParamIndex,
) -> Option<DefaultValidation<'db>> {
    let template = match generic_default(db, owner, param_idx.0) {
        Ok(Some(template)) => template,
        Ok(None) => return None,
        Err(error) => return Some(DefaultValidation::Invalid(*error)),
    };
    let checks = check_generic_default_body_types(db, owner, param_idx.0);
    if checks.iter().any(|check| !check.diagnostics.is_empty()) {
        return Some(DefaultValidation::Invalid(DefaultLowerError::new(
            db,
            InvalidCause::Other,
            None,
        )));
    }
    Some(DefaultValidation::Checked(template.clone()))
}

/// This is a deferred semantic template, not proof that its const bodies have
/// been validated. Declaration diagnostics check bodies independently of use.
#[salsa::tracked(cycle_initial=default_cycle_initial)]
pub(crate) fn generic_default<'db>(
    db: &'db dyn HirAnalysisDb,
    owner: GenericParamOwner<'db>,
    param_idx: usize,
) -> Result<Option<GenericDefault<'db>>, DefaultLowerError<'db>> {
    if has_forward_source_dependency(db, owner, param_idx) {
        // Diagnosed from HIR without entering type/constraint lowering.
        return Err(DefaultLowerError::new(db, InvalidCause::Other, None));
    }
    let view = owner.param_view(db, param_idx);
    match view.param {
        GenericParam::Type(param) => {
            let Some(hir_ty) = param.default_ty else {
                return Ok(None);
            };
            let lowered = lower_hir_ty_with_resolutions(
                db,
                hir_ty,
                owner.scope(),
                default_assumptions(db, owner),
                TypePosition::Type,
                ConstBodyLowering::Deferred,
            );
            let ty = lowered.ty;
            let set = collect_generic_params(db, owner);
            let formal = set
                .param_by_original_idx(db, param_idx)
                .ok_or_else(|| DefaultLowerError::new(db, InvalidCause::TypeLoweringCycle, None))?;
            reject_forward_dependency(db, set, param_idx, ty)?;
            let ty = check_argument(db, ty, formal.kind(db), None, false)
                .map_err(|failure| DefaultLowerError::new(db, failure.into_cause(), None))?;
            Ok(Some(GenericDefault::Type {
                ty: Binder::bind(owner, ty),
                formed_types: Binder::bind(owner, lowered.into_template_types(db)),
            }))
        }
        GenericParam::Const(param) => {
            let Some(value) = param.default else {
                return Ok(None);
            };
            let set = collect_generic_params(db, owner);
            let expected = set
                .param_by_original_idx(db, param_idx)
                .and_then(|ty| match ty.data(db) {
                    TyData::ConstTy(ty) => Some(ty.ty(db)),
                    _ => None,
                })
                .ok_or_else(|| DefaultLowerError::new(db, InvalidCause::TypeLoweringCycle, None))?;
            reject_forward_dependency(db, set, param_idx, expected)?;
            Ok(Some(GenericDefault::Const {
                value,
                expected: Binder::bind(owner, expected),
            }))
        }
    }
}

/// Whether a default names its own or a later parameter in source.
fn has_forward_source_dependency<'db>(
    db: &'db dyn HirAnalysisDb,
    owner: GenericParamOwner<'db>,
    param_idx: usize,
) -> bool {
    default_dependencies(db, owner, param_idx)
        .iter()
        .any(|&idx| idx >= param_idx)
}

/// Inspect the construction recipe after member identity and aliases have
/// been resolved. Equality predicates on the declaration are not recipe data.
fn reject_forward_dependency<'db>(
    db: &'db dyn HirAnalysisDb,
    set: GenericParamTypeSet<'db>,
    param_idx: usize,
    ty: TyId<'db>,
) -> Result<(), DefaultLowerError<'db>> {
    struct Finder<'db> {
        db: &'db dyn HirAnalysisDb,
        owner: ScopeId<'db>,
        first_forbidden_slot: usize,
        found: Option<IdentId<'db>>,
    }

    impl<'db> TyVisitor<'db> for Finder<'db> {
        fn db(&self) -> &'db dyn HirAnalysisDb {
            self.db
        }

        fn visit_param(&mut self, param: &TyParam<'db>) {
            if param.owner == self.owner && param.idx >= self.first_forbidden_slot {
                self.found.get_or_insert(param.name);
            }
        }

        fn visit_const_param(&mut self, param: &TyParam<'db>, const_ty_ty: TyId<'db>) {
            self.visit_param(param);
            self.visit_ty(const_ty_ty);
        }
    }

    let mut finder = Finder {
        db,
        owner: set.scope(db),
        first_forbidden_slot: set.offset_to_explicit_params_position(db) + param_idx,
        found: None,
    };
    ty.visit_with(&mut finder);
    match finder.found {
        Some(name) => Err(DefaultLowerError::new(db, InvalidCause::Other, Some(name))),
        None => Ok(()),
    }
}

fn default_cycle_initial<'db>(
    db: &'db dyn HirAnalysisDb,
    _: salsa::Id,
    _owner: GenericParamOwner<'db>,
    _param_idx: usize,
) -> Result<Option<GenericDefault<'db>>, DefaultLowerError<'db>> {
    Err(DefaultLowerError::new(
        db,
        InvalidCause::TypeLoweringCycle,
        None,
    ))
}

pub(crate) fn type_default_diags<'db>(
    db: &'db dyn HirAnalysisDb,
    owner: GenericParamOwner<'db>,
) -> Vec<TyDiagCollection<'db>> {
    let mut diags = Vec::new();
    for view in owner.params(db) {
        let GenericParam::Type(param) = view.param else {
            continue;
        };
        let Some(hir_ty) = param.default_ty else {
            continue;
        };
        if has_forward_source_dependency(db, owner, view.idx) {
            continue;
        }
        let span = view.span().into_type_param().default_ty();
        let mut errors = check_written_ty(
            db,
            owner.scope(),
            hir_ty,
            span.clone(),
            default_assumptions(db, owner),
            ConstBodyLowering::Deferred,
        );
        if errors.is_empty()
            && let Err(error) = generic_default(db, owner, view.idx)
        {
            if let Some(name) = error.forward_ref(db) {
                errors.push(
                    TyLowerDiag::GenericDefaultForwardRef {
                        span: view.span(),
                        name,
                    }
                    .into(),
                );
            } else {
                errors.extend(emit_invalid_ty_error(
                    db,
                    TyId::invalid(db, error.cause(db).clone()),
                    span.into(),
                ));
            }
        }
        diags.extend(errors);
    }
    diags
}

/// Applications own fresh source identities; identity normalization does not.
#[derive(Clone, Copy)]
pub(crate) enum DefaultApplication<'a, 'db> {
    StructuralMetadata(&'a LoweringContext<'db>),
    CheckedMetadata(&'a LoweringContext<'db>),
    Evaluate(&'a LoweringContext<'db>),
    Identity,
}

impl<'a, 'db> DefaultApplication<'a, 'db> {
    fn lowering_cx(self) -> Option<&'a LoweringContext<'db>> {
        match self {
            Self::StructuralMetadata(lowering_cx)
            | Self::CheckedMetadata(lowering_cx)
            | Self::Evaluate(lowering_cx) => Some(lowering_cx),
            Self::Identity => None,
        }
    }

    fn evaluates(self) -> bool {
        matches!(self, Self::Evaluate(_) | Self::Identity)
    }

    fn checks_default(self) -> bool {
        matches!(self, Self::CheckedMetadata(_))
    }

    fn const_policy(self) -> UnevaluatedConstPolicy {
        if self
            .lowering_cx()
            .is_some_and(|lowering_cx| lowering_cx.const_bodies() == ConstBodyLowering::Deferred)
        {
            UnevaluatedConstPolicy::DeferValidation
        } else if self.evaluates() {
            UnevaluatedConstPolicy::Evaluate
        } else {
            UnevaluatedConstPolicy::Preserve
        }
    }
}

#[derive(Debug, Clone)]
pub(crate) struct GenericArgError<'db> {
    pub index: usize,
    pub from_default: bool,
    pub origin: ArgumentFailureOrigin,
    pub cause: InvalidCause<'db>,
    pub diagnostic_owner: Option<DefaultDiagnosticOwner<'db>>,
}

impl<'db> GenericArgError<'db> {
    /// The cause an application of the declaration carries. A failed default
    /// is diagnosed once, at its declaration, so an application that requests
    /// it holds an invalid type with no diagnostic of its own.
    pub(crate) fn into_application_cause(self) -> InvalidCause<'db> {
        if self.diagnostic_owner.is_some() {
            InvalidCause::Other
        } else {
            self.cause
        }
    }
}

pub(crate) fn check_argument<'db>(
    db: &'db dyn HirAnalysisDb,
    arg: TyId<'db>,
    kind: &Kind<'db>,
    expected: Option<TyId<'db>>,
    evaluate: bool,
) -> Result<TyId<'db>, ArgumentFailure<'db>> {
    if let Some(cause) = arg.invalid_cause(db) {
        return Err(ArgumentFailure::Forwarded(cause));
    }
    let arg = arg.check_argument_const(db, expected, evaluate)?;
    let arg = tuple_as_shape(db, kind, arg);
    if !kind.does_match(arg.kind(db)) {
        return Err(ArgumentFailure::Local(InvalidCause::KindMismatch {
            expected: Some(kind.clone()),
            given: arg,
        }));
    }
    if let Some(cause) = first_invalid_ty_cause(db, arg) {
        return Err(ArgumentFailure::Forwarded(cause));
    }
    Ok(arg)
}

pub(crate) fn const_parameter_expectation<'db>(
    db: &'db dyn HirAnalysisDb,
    formal: TyId<'db>,
    subst: ParameterSubst<'_, 'db>,
) -> Result<Option<TyId<'db>>, SubstError<'db>> {
    formal
        .const_ty_ty(db)
        .map(|expected| subst.apply(db, expected))
        .transpose()
}

/// A tuple type given for a shape lists views: `Fn<(A, B)>` takes `ref A` and
/// `ref B`. Any other argument, and any other kind, is left as it is.
pub(crate) fn tuple_as_shape<'db>(
    db: &'db dyn HirAnalysisDb,
    kind: &Kind<'db>,
    arg: TyId<'db>,
) -> TyId<'db> {
    let (base, elems) = arg.decompose_ty_app(db);
    if *kind == Kind::Shape
        && matches!(
            base.data(db),
            TyData::TyBase(TyBase::Prim(PrimTy::Tuple(_)))
        )
    {
        let params: Vec<_> = elems
            .iter()
            .map(|&elem| Shape::Access(BorrowKind::Ref, elem))
            .collect();
        TyId::params_shape(db, &params)
    } else {
        arg
    }
}

impl<'db> GenericParamTypeSet<'db> {
    pub(crate) fn complete_args(
        self,
        db: &'db dyn HirAnalysisDb,
        implicit: &[TyId<'db>],
        provided: &[TyId<'db>],
        application: DefaultApplication<'_, 'db>,
    ) -> Result<Vec<TyId<'db>>, GenericArgError<'db>> {
        let offset = self.offset_to_explicit_params_position(db);
        let params = self.params(db);
        let owner = GenericParamOwner::from_item_opt(self.scope(db).item())
            .expect("generic parameter owner");
        assert!(
            !application.checks_default() || self.basis(db) == ParamBasis::Full,
            "checked default completion requires the full parameter schema"
        );
        if implicit.len() != offset {
            return Err(GenericArgError {
                index: 0,
                from_default: false,
                origin: ArgumentFailureOrigin::Application,
                cause: InvalidCause::TypeLoweringCycle,
                diagnostic_owner: None,
            });
        }
        if provided.len() > self.explicit_param_count(db) {
            return Err(GenericArgError {
                index: self.explicit_param_count(db),
                from_default: false,
                origin: ArgumentFailureOrigin::Application,
                cause: InvalidCause::TooManyGenericArgs {
                    expected: self.explicit_param_count(db),
                    given: provided.len(),
                },
                diagnostic_owner: None,
            });
        }
        let mut args = implicit.to_vec();
        let completion: Result<(), GenericArgError<'db>> = (|| {
            for (source_param_idx, &formal) in params.iter().skip(offset).enumerate() {
                let index = SourceParamIndex(source_param_idx);
                let domain = param_schema(db, owner, self.basis(db))
                    .allowed_default_dependencies(db, index)
                    .expect("default prefix must name a source parameter");
                let subst = CompleteSubst::new(domain, db, args.clone()).unwrap_or_else(|error| {
                    panic!("invalid default prefix for {owner:?}: {error:?}")
                });
                let expected =
                    const_parameter_expectation(db, formal, ParameterSubst::Complete(&subst))
                        .unwrap_or_else(|error| {
                            panic!("invalid const parameter type for {owner:?}: {error:?}")
                        });
                let from_default = source_param_idx >= provided.len();
                let arg = match provided.get(source_param_idx) {
                    Some(&arg) => Some(arg),
                    None => default_arg(db, owner, index, &subst, application)?,
                };
                let Some(arg) = arg else { break };
                // Explicit eager const arguments must have the same identity
                // here as after TyId::app; later defaults capture this prefix.
                // Deferred metadata and omitted defaults stay unevaluated.
                let evaluate = application.evaluates()
                    || (!from_default && !arg.preserves_const_arg_metadata(db));
                let arg = check_argument(db, arg, formal.kind(db), expected, evaluate).map_err(
                    |failure| GenericArgError {
                        index: source_param_idx,
                        from_default,
                        origin: failure.origin(),
                        cause: failure.into_cause(),
                        diagnostic_owner: None,
                    },
                )?;
                args.push(arg);
            }
            Ok(())
        })();
        // The value of a default uses the ordered prefix. A separate operand
        // erased by the default can depend on a later argument through a
        // projection, so substitute those operands after values are collected.
        let first_default = offset + provided.len();
        if first_default < args.len()
            && let Some(lowering_cx) = application.lowering_cx()
        {
            lowering_cx.record_formed_types(|terms| {
                let schema = param_schema(db, owner, self.basis(db));
                let domain = ParamDomainId::prefix(db, schema, args.len());
                let subst = CompleteSubst::new(domain, db, args.clone())
                    .expect("the recorded prefix contains the arguments just completed");
                for (index, &arg) in args.iter().enumerate().skip(first_default) {
                    if arg.flags(db).intersects(
                        TyFlags::HAS_PARAM
                            | TyFlags::HAS_VAR
                            | TyFlags::HAS_PROJECTION
                            | TyFlags::HAS_FAMILY,
                    ) {
                        terms.push(arg);
                    }
                    terms.extend(instantiate_formed_default_types(
                        db,
                        owner,
                        index - offset,
                        &subst,
                    ));
                }
            });
        }
        completion?;
        Ok(args.split_off(offset))
    }
}

/// Instantiates `owner`'s default for `index` under `subst`, the substitution
/// of the arguments preceding it. A failure retrieving the declaration
/// carries its diagnostic owner into the application.
fn default_arg<'db>(
    db: &'db dyn HirAnalysisDb,
    owner: GenericParamOwner<'db>,
    index: SourceParamIndex,
    subst: &CompleteSubst<'db>,
    application: DefaultApplication<'_, 'db>,
) -> Result<Option<TyId<'db>>, GenericArgError<'db>> {
    let default = if application.checks_default() {
        match checked_generic_default(db, owner, index) {
            Some(DefaultValidation::Checked(template)) => Ok(Some(template)),
            Some(DefaultValidation::Invalid(error)) => Err(error),
            None => Ok(None),
        }
    } else {
        generic_default(db, owner, index.0)
            .as_ref()
            .map(Option::as_ref)
    };
    let default = default.map_err(|error| {
        let cause = error.cause(db).clone();
        // Structural discovery can still be in a cycle involving this
        // application. That recovery result has no settled declaration owner.
        let owned =
            application.checks_default() || !matches!(cause, InvalidCause::TypeLoweringCycle);
        GenericArgError {
            index: index.0,
            from_default: true,
            origin: ArgumentFailureOrigin::Input,
            cause,
            diagnostic_owner: owned.then_some(DefaultDiagnosticOwner {
                owner,
                param: index,
            }),
        }
    })?;
    Ok(default.map(|default| match default {
        GenericDefault::Type { ty, .. } => {
            instantiate_type_default(db, owner, *ty, subst, application)
        }
        GenericDefault::Const { value, expected } => {
            instantiate_const_default(db, owner, index, *value, *expected, subst, application)
        }
    }))
}

fn instantiate_formed_default_types<'db>(
    db: &'db dyn HirAnalysisDb,
    owner: GenericParamOwner<'db>,
    index: usize,
    subst: &CompleteSubst<'db>,
) -> Vec<TyId<'db>> {
    let Ok(Some(GenericDefault::Type { formed_types, .. })) = generic_default(db, owner, index)
    else {
        return Vec::new();
    };
    match formed_types.clone().instantiate_subst(db, subst) {
        Ok(types) => types,
        Err(SubstError::InvalidDomain(_)) => Vec::new(),
        Err(_) => {
            // When completion stopped on another slot, a retained projection
            // can still name an unavailable argument. Keep the independent
            // operands whose substitutions did complete.
            let available = ParameterSubst::Complete(subst);
            formed_types
                .skip_binder()
                .iter()
                .filter_map(|&ty| available.apply(db, ty).ok())
                .collect()
        }
    }
}

/// A trait instance retains the argument that its default produced. Its use
/// also validates any types the default formed and erased while producing it.
pub(super) fn completed_default_formed_types<'db>(
    db: &'db dyn HirAnalysisDb,
    owner: GenericParamOwner<'db>,
    index: usize,
    args: &[TyId<'db>],
) -> Vec<TyId<'db>> {
    let Ok(subst) = CompleteSubst::for_owner(db, owner, args.to_vec()) else {
        return Vec::new();
    };
    instantiate_formed_default_types(db, owner, index, &subst)
}

/// Visits the finalized default arguments of a trait reference and the types
/// their templates formed along the way.
pub(crate) fn visit_trait_default_types<'db>(
    db: &'db dyn HirAnalysisDb,
    inst: TraitInstId<'db>,
    explicit_args: usize,
    mut visit: impl FnMut(TyId<'db>),
) {
    let args = inst.args(db);
    let owner = inst.def(db).into();
    for (index, &arg) in args.iter().enumerate().skip(explicit_args + 1) {
        visit(arg);
        for ty in completed_default_formed_types(db, owner, index - 1, args) {
            visit(ty);
        }
    }
}

fn instantiate_type_default<'db>(
    db: &'db dyn HirAnalysisDb,
    owner: GenericParamOwner<'db>,
    template: Binder<'db, TyId<'db>>,
    subst: &CompleteSubst<'db>,
    application: DefaultApplication<'_, 'db>,
) -> TyId<'db> {
    let applied = template
        .instantiate_subst(db, subst)
        .unwrap_or_else(|error| panic!("invalid default template for {owner:?}: {error:?}"));
    if matches!(application, DefaultApplication::Evaluate(_)) {
        canonicalize_ty_for_mode(
            db,
            applied,
            ConstCanonEnv::new(owner.scope(), PredicateListId::empty_list(db), None),
            ConstCanonMode::Identity,
        )
    } else {
        applied
    }
}

fn instantiate_const_default<'db>(
    db: &'db dyn HirAnalysisDb,
    owner: GenericParamOwner<'db>,
    index: SourceParamIndex,
    value: Body<'db>,
    expected: Binder<'db, TyId<'db>>,
    subst: &CompleteSubst<'db>,
    application: DefaultApplication<'_, 'db>,
) -> TyId<'db> {
    let template_ty = expected.instantiate_identity();
    let expected = expected
        .instantiate_subst(db, subst)
        .unwrap_or_else(|error| panic!("invalid const default type for {owner:?}: {error:?}"));
    let value = ConstTyId::unevaluated(
        db,
        Partial::Present(value),
        Some(template_ty),
        Some(expected),
        ConstCaptureEnv::bound(db, owner, Some(index), subst.values().to_vec()),
        application.const_policy(),
    );
    TyId::const_ty(db, value)
}

/// Parameter dependencies are a property of the source, not of successful type
/// lowering. In particular, an unresolved `T::Item` still refers to `T`.
#[salsa::tracked]
pub(crate) fn default_dependencies<'db>(
    db: &'db dyn HirAnalysisDb,
    owner: GenericParamOwner<'db>,
    param_idx: usize,
) -> Vec<usize> {
    let mut collector = DefaultDependencies {
        db,
        owner,
        indices: Vec::new(),
    };
    visit_default(db, owner, param_idx, &mut collector);
    collector.indices.sort_unstable();
    collector.indices.dedup();
    collector.indices
}

/// The parameter whose default `body` is written in, directly or nested in
/// another const body. That default is evaluated with only the parameters
/// before it, so `body` can read only those.
pub(crate) fn default_param_of_body<'db>(
    db: &'db dyn HirAnalysisDb,
    owner: GenericParamOwner<'db>,
    body: Body<'db>,
) -> Option<SourceParamIndex> {
    owner
        .params(db)
        .find(|view| default_const_bodies(db, owner, view.idx).contains(&body))
        .map(|view| SourceParamIndex(view.idx))
}

/// The const bodies written in a parameter's default.
#[salsa::tracked]
fn default_const_bodies<'db>(
    db: &'db dyn HirAnalysisDb,
    owner: GenericParamOwner<'db>,
    param_idx: usize,
) -> Vec<Body<'db>> {
    let mut collector = DefaultConstBodies { bodies: Vec::new() };
    visit_default(db, owner, param_idx, &mut collector);
    collector.bodies
}

fn visit_default<'db>(
    db: &'db dyn HirAnalysisDb,
    owner: GenericParamOwner<'db>,
    param_idx: usize,
    visitor: &mut impl Visitor<'db>,
) {
    let view = owner.param_view(db, param_idx);
    match view.param {
        GenericParam::Type(param) => {
            if let Some(ty) = param.default_ty {
                let mut ctxt = VisitorCtxt::new(
                    db,
                    owner.scope(),
                    view.span().into_type_param().default_ty(),
                );
                visitor.visit_ty(&mut ctxt, ty);
            }
        }
        GenericParam::Const(param) => {
            if let Some(body) = param.default {
                visitor.visit_body(&mut VisitorCtxt::with_body(db, body), body);
            }
        }
    }
}

struct DefaultConstBodies<'db> {
    bodies: Vec<Body<'db>>,
}

impl<'db> Visitor<'db> for DefaultConstBodies<'db> {
    fn visit_body(&mut self, ctxt: &mut VisitorCtxt<'db, LazyBodySpan<'db>>, body: Body<'db>) {
        self.bodies.push(body);
        walk_body(self, ctxt, body);
    }
}

struct DefaultDependencies<'db> {
    db: &'db dyn HirAnalysisDb,
    owner: GenericParamOwner<'db>,
    indices: Vec<usize>,
}

impl<'db> Visitor<'db> for DefaultDependencies<'db> {
    fn visit_path(&mut self, ctxt: &mut VisitorCtxt<'db, LazyPathSpan<'db>>, path: PathId<'db>) {
        visit_path_parameter_keys(self.db, ctxt.scope(), path, |key| {
            if let ParamKey::Source { owner, index } = key
                && owner == self.owner
            {
                self.indices.push(index.0);
            }
        });
        // Includes qualified receivers and generic arguments on every segment,
        // as well as const bodies nested inside a type.
        walk_path(self, ctxt, path);
    }
}

fn visit_path_parameter_keys<'db>(
    db: &'db dyn HirAnalysisDb,
    scope: ScopeId<'db>,
    path: PathId<'db>,
    mut visit: impl FnMut(ParamKey<'db>),
) {
    let Some(name) = path.root_ident(db) else {
        return;
    };
    let query = EarlyNameQueryId::new(db, name, scope, QueryDirective::new());
    for resolution in resolve_query(db, query).iter_ok() {
        match resolution.kind {
            NameResKind::Scope(ScopeId::GenericParam(item, index)) => {
                if let Some(owner) = GenericParamOwner::from_item_opt(item) {
                    visit(ParamKey::Source {
                        owner,
                        index: SourceParamIndex(usize::from(index)),
                    });
                }
            }
            NameResKind::Scope(ScopeId::Item(ItemKind::Trait(trait_))) if name.is_self_ty(db) => {
                visit(ParamKey::TraitSelf(trait_));
            }
            _ => {}
        }
    }
}

/// Free parameter occurrences in a deferred constant. The capture domain
/// describes what the body can read. Use the written paths and the resolved
/// operands (including inferred call arguments) to see what it actually names.
#[salsa::tracked(returns(ref), cycle_initial=const_body_parameter_dependencies_cycle)]
pub(crate) fn const_body_parameter_dependencies<'db>(
    db: &'db dyn HirAnalysisDb,
    body: Body<'db>,
    expected: TyId<'db>,
    owner: GenericParamOwner<'db>,
) -> Option<Vec<ParamKey<'db>>> {
    let body_owner = BodyOwner::AnonConstBody { body, expected };
    let (diags, typed) = infer_body(db, body_owner);
    if typed.body() != Some(body)
        || typed.result_ty().has_invalid(db)
        || !diags_allow_evaluation(db, diags)
    {
        return None;
    }
    let mut collector = ConstBodyDependencies {
        db,
        typed,
        schema: param_schema(db, owner, ParamBasis::Full),
        keys: Default::default(),
        seen: Default::default(),
        nested_expected: expression_const_bodies(db, body_owner, body, typed)
            .into_iter()
            .collect(),
        visited_bodies: Default::default(),
        deferred_operands: Default::default(),
        resolved_value_root: None,
        inside_written_type: false,
        opaque: false,
    };
    collector.visit_body(&mut VisitorCtxt::with_body(db, body), body);
    while let Some(const_ty) = collector.deferred_operands.pop() {
        let ConstTyData::UnEvaluated { body, capture, .. } = const_ty.data(db) else {
            unreachable!();
        };
        if !collector.visited_bodies.contains(body) {
            // Implicit operands have no source body in this walk. Keep their
            // capture dependencies when they cannot be attributed to reads.
            match capture {
                ConstCaptureEnv::Bound(subst) => subst.values().visit_with(&mut collector),
                ConstCaptureEnv::Identity(_) => collector.opaque = true,
                ConstCaptureEnv::Empty => {}
            }
        }
    }
    (!collector.opaque).then(|| collector.keys.into_iter().collect())
}

fn const_body_parameter_dependencies_cycle<'db>(
    _db: &'db dyn HirAnalysisDb,
    _: salsa::Id,
    _body: Body<'db>,
    _expected: TyId<'db>,
    _owner: GenericParamOwner<'db>,
) -> Option<Vec<ParamKey<'db>>> {
    None
}

struct ConstBodyDependencies<'db> {
    db: &'db dyn HirAnalysisDb,
    typed: &'db TypedBody<'db>,
    schema: ParamSchemaId<'db>,
    keys: common::indexmap::IndexSet<ParamKey<'db>>,
    seen: FxHashSet<TyId<'db>>,
    nested_expected: FxHashMap<Body<'db>, TyId<'db>>,
    visited_bodies: FxHashSet<Body<'db>>,
    deferred_operands: Vec<ConstTyId<'db>>,
    resolved_value_root: Option<PathId<'db>>,
    inside_written_type: bool,
    opaque: bool,
}

impl<'db> TyVisitor<'db> for ConstBodyDependencies<'db> {
    fn db(&self) -> &'db dyn HirAnalysisDb {
        self.db
    }

    fn visit_ty(&mut self, ty: TyId<'db>) {
        if self.seen.insert(ty) {
            if let Some(key) = self.schema.original_key(self.db, ty) {
                self.keys.insert(key);
            }
            walk_ty(self, ty);
        }
    }

    fn visit_const_ty(&mut self, const_ty: &ConstTyId<'db>) {
        if let ConstTyData::UnEvaluated {
            body,
            template_ty,
            ty,
            ..
        } = const_ty.data(self.db)
        {
            if let Some(expected) = template_ty.or(*ty) {
                self.nested_expected.entry(*body).or_insert(expected);
            }
            self.deferred_operands.push(*const_ty);
            const_ty.ty(self.db).visit_with(self);
        } else {
            walk_const_ty(self, const_ty);
        }
    }
}

impl<'db> Visitor<'db> for ConstBodyDependencies<'db> {
    fn visit_item(&mut self, _: &mut VisitorCtxt<'db, LazyItemSpan<'db>>, _: ItemKind<'db>) {
        // Nested items own their bodies. The expression and type walk below
        // reaches the operands of this body at their actual use sites.
    }

    fn visit_body(&mut self, ctxt: &mut VisitorCtxt<'db, LazyBodySpan<'db>>, body: Body<'db>) {
        self.visited_bodies.insert(body);
        if self.typed.body() == Some(body) {
            walk_body(self, ctxt, body);
        } else if const_body_is_literal(self.db, body) {
            // A literal has no names or implicit operands to resolve.
            if let Some(&expected) = self.nested_expected.get(&body) {
                expected.visit_with(self);
            }
        } else if let Some(keys) = self.nested_expected.get(&body).and_then(|&expected| {
            const_body_parameter_dependencies(self.db, body, expected, self.schema.owner(self.db))
                .as_ref()
        }) {
            self.keys.extend(keys.iter().copied());
        } else {
            // A separately inferred body whose expected type was erased before
            // inference needs a type template to resolve implicit operands.
            self.opaque = true;
        }
    }

    fn visit_ty(&mut self, ctxt: &mut VisitorCtxt<'db, LazyTySpan<'db>>, ty: TypeId<'db>) {
        let inside = std::mem::replace(&mut self.inside_written_type, true);
        if !inside && let Some(span) = ctxt.span() {
            self.nested_expected.extend(written_type_const_args(
                self.db,
                ty,
                span,
                ctxt.scope(),
                self.typed.assumptions(),
                TypeDefaultConstSlots::All,
            ));
        }
        walk_type(self, ctxt, ty);
        self.inside_written_type = inside;
    }

    fn visit_trait_ref(
        &mut self,
        ctxt: &mut VisitorCtxt<'db, LazyTraitRefSpan<'db>>,
        reference: TraitRefId<'db>,
    ) {
        if !self.inside_written_type
            && let Some(path) = reference.path(self.db).to_opt()
        {
            self.nested_expected.extend(trait_ref_const_args(
                self.db,
                path,
                ctxt.scope(),
                self.typed.assumptions(),
            ));
        }
        walk_trait_ref(self, ctxt, reference);
    }

    fn visit_expr(
        &mut self,
        ctxt: &mut VisitorCtxt<'db, LazyExprSpan<'db>>,
        expr: ExprId,
        data: &Expr<'db>,
    ) {
        if self.typed.body() == Some(ctxt.body()) {
            let typed = self.typed;
            typed.expr_ty(self.db, expr).visit_with(self);
            if let Some(callable) = typed.callable_expr(expr) {
                callable.generic_args().visit_with(self);
                if let Some(inst) = callable.trait_inst() {
                    inst.visit_with(self);
                }
            }
            let const_ref = typed.expr_const_ref(expr);
            match const_ref {
                Some(ConstRef::TraitConst { use_, .. }) => use_.inst().visit_with(self),
                Some(ConstRef::InherentConst(use_)) => use_.receiver_ty().visit_with(self),
                _ => {}
            }
            let value_ref = typed.value_path_ref(expr);
            if let Some(ValuePathRef::TypeConst(ty)) = value_ref {
                ty.visit_with(self);
            }
            if let Expr::Path(Partial::Present(path)) = data
                && path.parent(self.db).is_none()
                && (typed.expr_binding(expr).is_some()
                    || const_ref.is_some()
                    || value_ref.is_some())
            {
                // Only the selected root is a dependency. The arguments
                // written after it still need the source walk.
                self.resolved_value_root = Some(*path);
            }
        }
        walk_expr(self, ctxt, expr);
    }

    fn visit_pat(
        &mut self,
        ctxt: &mut VisitorCtxt<'db, LazyPatSpan<'db>>,
        pat: PatId,
        data: &Pat<'db>,
    ) {
        if self.typed.body() == Some(ctxt.body()) {
            self.typed.pat_ty(self.db, pat).visit_with(self);
            if matches!(data, Pat::Path(..)) && self.typed.pat_binding(pat).is_some() {
                return;
            }
        }
        walk_pat(self, ctxt, pat);
    }

    fn visit_path(&mut self, ctxt: &mut VisitorCtxt<'db, LazyPathSpan<'db>>, path: PathId<'db>) {
        if self.resolved_value_root.take() != Some(path) {
            visit_path_parameter_keys(self.db, ctxt.scope(), path, |key| {
                self.keys.insert(key);
            });
        }
        walk_path(self, ctxt, path);
    }
}

fn const_body_is_literal<'db>(db: &'db dyn HirAnalysisDb, body: Body<'db>) -> bool {
    let mut expr = body.expr(db);
    loop {
        match expr.data(db, body) {
            Partial::Present(Expr::Lit(_)) => return true,
            Partial::Present(Expr::Block(stmts, _)) => {
                let [stmt] = stmts.as_slice() else {
                    return false;
                };
                let Partial::Present(Stmt::Expr(tail)) = stmt.data(db, body) else {
                    return false;
                };
                expr = *tail;
            }
            _ => return false,
        }
    }
}

#[cfg(test)]
mod tests {
    use camino::Utf8PathBuf;

    use crate::analysis::ty::ty_lower::{ParamSchemaId, SubstError};

    use super::*;
    use crate::{
        analysis::semantic::runtime_size_bytes,
        analysis::ty::{
            const_ty::{ConstTyData, const_body_assumptions},
            ty_lower::collect_source_generic_params,
        },
        test_db::{HirAnalysisTestDb, find_func},
    };

    #[test]
    fn closed_nested_array_length_does_not_capture_open_trait_formals() {
        let mut db = HirAnalysisTestDb::default();
        let file = db.new_stand_alone(
            Utf8PathBuf::from("const_body_dependencies.fe"),
            r#"
trait Bar {}
struct Arr<const N: usize> {}
trait T<const N: usize, const M: usize = 4>
    where Arr<{
        var i: usize = 0
        while i < N {
            let _: [u8; {1}] = [0]
            i += 1
        }
        i
    }>: Bar
{}
"#,
        );
        let (module, _) = db.top_mod(file);
        let trait_ = module
            .children_non_nested(&db)
            .find_map(|item| {
                let ItemKind::Trait(trait_) = item else {
                    return None;
                };
                (trait_.name(&db).to_opt()?.data(&db).as_str() == "T").then_some(trait_)
            })
            .unwrap();
        let owner = GenericParamOwner::Trait(trait_);
        let requirements =
            super::super::trait_resolution::constraint::collect_constraints(&db, owner)
                .instantiate_identity();
        let bound = requirements.list(&db)[0];
        let arg = bound.self_ty(&db).generic_args(&db)[0];
        let TyData::ConstTy(value) = arg.data(&db) else {
            panic!("{arg:?}")
        };
        let ConstTyData::UnEvaluated {
            body,
            ty,
            template_ty,
            ..
        } = value.data(&db)
        else {
            panic!("{value:?}")
        };
        let dependencies =
            const_body_parameter_dependencies(&db, *body, template_ty.or(*ty).unwrap(), owner);
        assert_eq!(
            dependencies.as_deref(),
            Some(
                [ParamKey::Source {
                    owner,
                    index: SourceParamIndex(0)
                }]
                .as_slice()
            )
        );
    }

    #[test]
    fn default_templates_do_not_evaluate_nested_const_bodies() {
        let mut db = HirAnalysisTestDb::default();
        let file = db.new_stand_alone(
            Utf8PathBuf::from("default_nested_const.fe"),
            r#"
fn array<const N: usize, T = [u8; { N + 1 }]>() {}
"#,
        );
        let (top_mod, _) = db.top_mod(file);
        let func = find_func(&db, top_mod, "array");
        let default = generic_default(&db, func.into(), 1)
            .as_ref()
            .unwrap()
            .as_ref()
            .unwrap();
        let GenericDefault::Type { ty: template, .. } = default else {
            panic!("type default")
        };
        let ty = template.instantiate_identity();
        let TyData::ConstTy(length) = ty.generic_args(&db)[1].data(&db) else {
            panic!("array length")
        };
        assert!(
            matches!(
                length.data(&db),
                ConstTyData::UnEvaluated {
                    policy: UnevaluatedConstPolicy::DeferValidation,
                    capture: ConstCaptureEnv::Identity(_),
                    ..
                }
            ),
            "actual length: {:?}",
            length.data(&db)
        );
        // The symbolic length has no concrete size until an application binds N.
        assert_eq!(runtime_size_bytes(&db, ty), Ok(None));
        let set = collect_generic_params(&db, func.into());
        let lowering_cx = LoweringContext::deferred();
        let arg = set.explicit_params(&db)[0];
        let args = set
            .complete_args(
                &db,
                &[],
                &[arg],
                DefaultApplication::StructuralMetadata(&lowering_cx),
            )
            .unwrap();
        let TyData::ConstTy(length) = args[1].generic_args(&db)[1].data(&db) else {
            panic!("array length")
        };
        let ConstTyData::UnEvaluated {
            capture, policy, ..
        } = length.data(&db)
        else {
            panic!("deferred length")
        };
        assert_eq!(*policy, UnevaluatedConstPolicy::DeferValidation);
        assert_eq!(capture.complete(&db).unwrap().values(), &[arg]);
    }

    #[test]
    fn default_body_assumes_only_what_earlier_parameters_express() {
        let mut db = HirAnalysisTestDb::default();
        let file = db.new_stand_alone(
            Utf8PathBuf::from("default_assumptions.fe"),
            r#"
trait Width { type Item }
trait Sub<X>: Width {}
trait Tag<const V: usize> {}
trait Earlier { const C: usize }
fn f<T: Earlier, const K: usize, const N: usize = 1, U = u8>()
where
    T: Sub<U>,
    T: Tag<K>,
    T: Tag<N>,
    T: Tag<{ K + 1 }>,
    T: Tag<{ T::C }>,
    T: Width<Item = U>,
{}
"#,
        );
        let (top_mod, _) = db.top_mod(file);
        let func = find_func(&db, top_mod, "f");
        let GenericDefault::Const { value, .. } = generic_default(&db, func.into(), 2)
            .as_ref()
            .unwrap()
            .as_ref()
            .unwrap()
        else {
            panic!("const default")
        };
        // `T: Sub<U>` and `T: Tag<N>` name later parameters. `T: Width` is
        // what `T: Sub<U>` implies, and what `T: Width<Item = U>` says of `T`.
        // The computed arguments were solved under the later bounds, but don't
        // depend on them.
        assert_eq!(
            const_body_assumptions(&db, value.scope()).pretty_print(&db),
            "{T: Earlier, T: Tag<const K: usize>, T: Tag<(const K: usize + 1)>, T: Tag<T::C>, T: Width}",
        );
    }

    #[test]
    fn completion_reports_invalid_defaults_and_explicit_arguments() {
        let mut db = HirAnalysisTestDb::default();
        let file = db.new_stand_alone(
            Utf8PathBuf::from("invalid_defaults.fe"),
            r#"
struct Wrap<T> {}
fn invalid<T = Wrap>() {}
fn valid<T = u256>() {}
"#,
        );
        let (top_mod, _) = db.top_mod(file);
        let invalid = find_func(&db, top_mod, "invalid");
        let valid = find_func(&db, top_mod, "valid");
        let error = collect_generic_params(&db, invalid.into())
            .complete_args(&db, &[], &[], DefaultApplication::Identity)
            .unwrap_err();
        assert!(error.from_default);
        assert_eq!(error.index, 0);
        assert!(matches!(error.cause, InvalidCause::KindMismatch { .. }));
        let error = collect_generic_params(&db, valid.into())
            .complete_args(
                &db,
                &[],
                &[TyId::invalid(&db, InvalidCause::ParseError)],
                DefaultApplication::Identity,
            )
            .unwrap_err();
        assert!(!error.from_default);
        assert_eq!(error.cause, InvalidCause::ParseError);
    }

    #[test]
    fn const_slot_defaults_reject_mismatched_arrows_and_keep_valid_partials() {
        let mut db = HirAnalysisTestDb::default();
        let file = db.new_stand_alone(
            Utf8PathBuf::from("const_slot_defaults.fe"),
            r#"
struct Buf<T, const N: usize> { data: [T; N] }
struct Fixed<const N: usize, T> { x: T }
fn bad_str<P: * -> * = String>() {}
fn bad_buf<P: * -> * = Buf<u8>>() {}
fn ok_fixed<P: * -> * = Fixed<4>>() {}
"#,
        );
        let (top_mod, _) = db.top_mod(file);
        for name in ["bad_str", "bad_buf"] {
            let func = find_func(&db, top_mod, name);
            let error = collect_generic_params(&db, func.into())
                .complete_args(&db, &[], &[], DefaultApplication::Identity)
                .unwrap_err();
            assert!(error.from_default, "{name} should fail from default");
            assert!(
                matches!(error.cause, InvalidCause::KindMismatch { .. }),
                "{name} should fail with KindMismatch, got {:?}",
                error.cause
            );
        }
        let ok_fixed = find_func(&db, top_mod, "ok_fixed");
        let completed = collect_generic_params(&db, ok_fixed.into())
            .complete_args(&db, &[], &[], DefaultApplication::Identity)
            .expect("Fixed<4> has kind * -> *");
        assert_eq!(completed.len(), 1);
    }

    #[test]
    fn checked_default_keeps_prefix_and_validation_in_both_query_orders() {
        for checked_first in [true, false] {
            let mut db = HirAnalysisTestDb::default();
            let file = db.new_stand_alone(
                Utf8PathBuf::from("checked_default_query_order.fe"),
                "fn f<const N: usize, T = [u8; { N + 1 }]>() {}",
            );
            let (module, _) = db.top_mod(file);
            let func = find_func(&db, module, "f");
            let owner = func.into();
            let validation = if checked_first {
                let checked = checked_generic_default(&db, owner, SourceParamIndex(1)).clone();
                collect_source_generic_params(&db, owner);
                checked
            } else {
                collect_source_generic_params(&db, owner);
                checked_generic_default(&db, owner, SourceParamIndex(1)).clone()
            };
            assert!(
                matches!(
                    validation,
                    Some(DefaultValidation::Checked(GenericDefault::Type { .. }))
                ),
                "expected checked symbolic default: {validation:?}"
            );
            db.assert_no_diags(module);
        }
    }

    #[test]
    fn binder_rejects_equal_length_foreign_schema() {
        let mut db = HirAnalysisTestDb::default();
        let file = db.new_stand_alone(
            Utf8PathBuf::from("default_template_schema.fe"),
            "fn f<T, U = T>() {}\nfn g<X, Y = X>() {}",
        );
        let (module, _) = db.top_mod(file);
        db.assert_no_diags(module);
        let f = find_func(&db, module, "f");
        let g = find_func(&db, module, "g");
        let Some(GenericDefault::Type { ty: template, .. }) =
            generic_default(&db, f.into(), 1).as_ref().unwrap().as_ref()
        else {
            panic!("type default")
        };
        let domain = ParamSchemaId::full(&db, f.into())
            .allowed_default_dependencies(&db, SourceParamIndex(1))
            .unwrap();
        let valid = CompleteSubst::new(domain, &db, vec![TyId::bool(&db)]).unwrap();
        assert_eq!(
            template.instantiate_subst(&db, &valid).unwrap(),
            TyId::bool(&db)
        );

        let foreign_domain = ParamSchemaId::full(&db, g.into())
            .allowed_default_dependencies(&db, SourceParamIndex(1))
            .unwrap();
        let foreign = CompleteSubst::new(foreign_domain, &db, vec![TyId::bool(&db)]).unwrap();
        assert!(matches!(
            template.instantiate_subst(&db, &foreign),
            Err(SubstError::InvalidDomain(domain)) if domain == foreign_domain
        ));
    }

    #[test]
    fn invalid_default_body_has_a_declaration_diagnostic_owner() {
        let mut db = HirAnalysisTestDb::default();
        let file = db.new_stand_alone(
            Utf8PathBuf::from("checked_invalid_default.fe"),
            "fn f<T = [u8; missing()]>() {}",
        );
        let (module, _) = db.top_mod(file);
        let func = find_func(&db, module, "f");
        assert!(matches!(generic_default(&db, func.into(), 0), Ok(Some(_))));
        assert!(
            matches!(
                checked_generic_default(&db, func.into(), SourceParamIndex(0)),
                Some(DefaultValidation::Invalid(_))
            ),
            "nested body was treated as checked"
        );
        assert!(!check_generic_default_body_types(&db, func.into(), 0).is_empty());
        let context = LoweringContext::new();
        let error = collect_generic_params(&db, func.into())
            .complete_args(&db, &[], &[], DefaultApplication::CheckedMetadata(&context))
            .unwrap_err();
        assert_eq!(
            error.diagnostic_owner,
            Some(DefaultDiagnosticOwner {
                owner: func.into(),
                param: SourceParamIndex(0),
            })
        );
        let diags = crate::test_db::format_diagnostics(&db, &db.run_on_top_mod(module));
        assert!(
            diags.contains("missing"),
            "missing declaration diagnostic: {diags}"
        );
    }
}
