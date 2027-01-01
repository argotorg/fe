//! Declaration-owned generic defaults and their application-site instantiation.

use salsa::SalsaValue;

use super::{
    binder::Binder,
    const_expr::ConstExpr,
    const_ty::{
        ConstBodyLowering, ConstCanonEnv, ConstCanonMode, ConstCaptureEnv, ConstTyData, ConstTyId,
        LoweringContext, UnevaluatedConstPolicy, canonicalize_ty_for_mode,
    },
    diagnostics::{TyDiagCollection, TyLowerDiag},
    shape::Shape,
    subst::{ParameterSubst, substitute_complete},
    trait_def::TraitInstId,
    trait_resolution::{
        PredicateListId, constraint::collect_candidate_constraints, explicit_trait_path_arg_count,
    },
    ty_check::{
        BodyOwner, ConstRef, ValuePathRef, check_generic_default_body_types,
        diags_allow_evaluation, infer_body,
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
            EarlyNameQueryId, NameResKind, QueryDirective, TypePosition,
            path_resolver::{resolve_trait_path_definition, resolve_type_path_definition},
            resolve_query,
        },
    },
    hir_def::{
        Body, Const, GenericParam, GenericParamOwner, GenericParamView, IdentId, ItemKind, Partial,
        PathId, Trait, TypeId, TypeKind, scope_graph::ScopeId,
    },
    semantic::trait_self_predicate,
    span::{item::LazyBodySpan, path::LazyPathSpan, types::LazyTySpan},
    visitor::{Visitor, VisitorCtxt, walk_body, walk_path, walk_type},
};
use rustc_hash::FxHashSet;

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
        formed_alias_apps: Binder<'db, Vec<super::ty_lower::FormedAliasApp<'db>>>,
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
            let (formed_types, formed_alias_apps) = lowered.into_template_obligations(db);
            Ok(Some(GenericDefault::Type {
                ty: Binder::bind(owner, ty),
                formed_types: Binder::bind(owner, formed_types),
                formed_alias_apps: Binder::bind(owner, formed_alias_apps),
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
            && let Ok(Some(GenericDefault::Type { ty, .. })) = generic_default(db, owner, view.idx)
        {
            let ty = super::normalize::normalize_ty(
                db,
                ty.instantiate_identity(),
                owner.scope(),
                default_assumptions(db, owner),
            );
            if ty.contains_root_only_provider(db) {
                errors.push(
                    TyLowerDiag::RootEffectTypeInValuePosition {
                        span: span.clone().into(),
                        ty,
                        position: "a generic type default",
                    }
                    .into(),
                );
            } else if ty.contains_denied_primitive(db, Some(owner.scope())) {
                errors.push(
                    TyLowerDiag::GpuU64RequiresCapability {
                        span: span.clone().into(),
                    }
                    .into(),
                );
            }
        }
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
    CallProbe(&'a LoweringContext<'db>),
    StructuralMetadata(&'a LoweringContext<'db>),
    ConstructedAlias(&'a CompleteSubst<'db>),
    CheckedMetadata(&'a LoweringContext<'db>),
    Evaluate(&'a LoweringContext<'db>),
    Identity,
}

impl<'a, 'db> DefaultApplication<'a, 'db> {
    fn lowering_cx(self) -> Option<&'a LoweringContext<'db>> {
        match self {
            Self::CallProbe(lowering_cx)
            | Self::StructuralMetadata(lowering_cx)
            | Self::CheckedMetadata(lowering_cx)
            | Self::Evaluate(lowering_cx) => Some(lowering_cx),
            Self::Identity | Self::ConstructedAlias(_) => None,
        }
    }

    fn retains_pending_slot(self, owner: GenericParamOwner<'db>) -> bool {
        matches!(self, Self::CallProbe(_))
            || matches!(
                owner,
                GenericParamOwner::Trait(_)
                    | GenericParamOwner::Struct(_)
                    | GenericParamOwner::Enum(_)
            )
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
    /// A fully populated application whose kind depends on a pending argument.
    /// Trait matching still needs its rigid arguments to rule out unrelated impls.
    pub pending_args: Option<Box<[TyId<'db>]>>,
    pub diagnostic_owner: Option<Box<DefaultDiagnosticOwner<'db>>>,
}

impl<'db> GenericArgError<'db> {
    /// The cause an application of the declaration carries. A failed default
    /// is diagnosed once, at its declaration, so an application that requests
    /// it holds an invalid type with no diagnostic of its own.
    pub(crate) fn into_application_cause(self) -> InvalidCause<'db> {
        if self.diagnostic_owner.is_some()
            && !matches!(self.cause, InvalidCause::PendingDependency(..))
        {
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

// Written applications match opaque caller kinds. A call also owns the
// inference variables in its implicit arguments and can refine them.
enum ArgumentKinds<'a, 'db> {
    Written(super::ty_def::KindMatcher<'db>),
    Call(&'a mut super::ty_def::KindUnifier<'db>),
}

impl<'db> ArgumentKinds<'_, 'db> {
    fn fresh_var(&mut self) -> Kind<'db> {
        match self {
            Self::Written(m) => m.fresh_var(),
            Self::Call(u) => u.fresh_var(),
        }
    }

    fn unify(
        &mut self,
        formal: &Kind<'db>,
        actual: &Kind<'db>,
    ) -> Result<(), super::ty_def::KindUnifyError<'db>> {
        match self {
            Self::Written(m) => m.unify(formal, actual),
            Self::Call(u) => u.unify(formal, actual),
        }
    }

    fn resolve(&self, kind: &Kind<'db>) -> Kind<'db> {
        match self {
            Self::Written(m) => m.resolve(kind),
            Self::Call(u) => u.resolve(kind),
        }
    }

    fn unsolved(&self, var: &Kind<'db>) -> bool {
        match self {
            Self::Written(m) => m.solution(var).is_none(),
            Self::Call(u) => u.resolve(var) == *var,
        }
    }
}

fn check_argument_with_kind_unifier<'db>(
    db: &'db dyn HirAnalysisDb,
    arg: TyId<'db>,
    declared_kind: &Kind<'db>,
    kind_map: &super::ty_def::KindSubst<'db>,
    kind_unifier: &mut ArgumentKinds<'_, 'db>,
    expected: Option<TyId<'db>>,
    evaluate: bool,
) -> Result<TyId<'db>, ArgumentFailure<'db>> {
    if let Some(cause) = arg.invalid_cause(db) {
        return Err(ArgumentFailure::Forwarded(cause));
    }
    let arg = arg.check_argument_const(db, expected, evaluate)?;
    // Only a formal declared directly as `shape` enables tuple-to-shape
    // conversion; inferring `K = shape` through another argument must not.
    let arg = tuple_as_shape(db, declared_kind, arg);
    let expected_kind = declared_kind.subst_kind_params(kind_map);
    if let Err(error) = kind_unifier.unify(&expected_kind, arg.kind(db)) {
        if let Some(cause) = error.domain_cause(db) {
            return Err(ArgumentFailure::Forwarded(cause));
        }
        let resolved_expected = kind_unifier.resolve(&expected_kind);
        return Err(ArgumentFailure::Local(InvalidCause::KindMismatch {
            expected: Some(resolved_expected),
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
        self.complete_with_kinds(
            db,
            implicit,
            provided,
            application,
            ArgumentKinds::Written(Default::default()),
        )
    }

    pub(crate) fn complete_call_args(
        self,
        db: &'db dyn HirAnalysisDb,
        implicit: &[TyId<'db>],
        provided: &[TyId<'db>],
        application: DefaultApplication<'_, 'db>,
        table: &mut super::unify::UnificationTable<'db>,
    ) -> Result<Vec<TyId<'db>>, GenericArgError<'db>> {
        let kinds = table.kind_unifier();
        let snapshot = kinds.snapshot();
        let result = self.complete_with_kinds(
            db,
            implicit,
            provided,
            application,
            ArgumentKinds::Call(kinds),
        );
        if result.is_err() {
            kinds.rollback_to(snapshot);
        }
        result
    }

    fn complete_with_kinds(
        self,
        db: &'db dyn HirAnalysisDb,
        implicit: &[TyId<'db>],
        provided: &[TyId<'db>],
        application: DefaultApplication<'_, 'db>,
        mut kind_unifier: ArgumentKinds<'_, 'db>,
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
                pending_args: None,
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
                pending_args: None,
                diagnostic_owner: None,
            });
        }

        let kind_map: super::ty_def::KindSubst<'db> = std::iter::once(owner)
            .chain(owner.parent(db))
            .flat_map(|decl| super::ty_lower::owner_kind_params(db, decl))
            .map(|kp| (kp, kind_unifier.fresh_var()))
            .collect();
        if !kind_map.is_empty() {
            for (&formal, &arg) in params.iter().zip(implicit.iter()) {
                let expected_kind = formal.kind(db).subst_kind_params(&kind_map);
                if let Err(error) = kind_unifier.unify(&expected_kind, arg.kind(db)) {
                    return Err(GenericArgError {
                        index: 0,
                        from_default: false,
                        origin: ArgumentFailureOrigin::Application,
                        cause: error.domain_cause(db).unwrap_or_else(|| {
                            InvalidCause::KindMismatch {
                                expected: Some(kind_unifier.resolve(&expected_kind)),
                                given: arg,
                            }
                        }),
                        pending_args: None,
                        diagnostic_owner: None,
                    });
                }
            }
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
                let arg = match (provided.get(source_param_idx), application) {
                    (Some(&arg), _) => Some(arg),
                    (None, DefaultApplication::ConstructedAlias(enclosing)) => {
                        // Build the default with symbolic prefix slots so the enclosing
                        // substitution never visits operands from the caller.
                        let identity = CompleteSubst::with_prefix(db, domain, &[]);
                        let Some(template) = default_arg(db, owner, index, &identity, application)?
                        else {
                            break;
                        };
                        Some(
                            substitute_complete(db, template, enclosing)
                                .and_then(|ty| substitute_complete(db, ty, &subst))
                                .map_err(|_| GenericArgError {
                                    index: source_param_idx,
                                    from_default: true,
                                    origin: ArgumentFailureOrigin::Application,
                                    cause: InvalidCause::Other,
                                    pending_args: None,
                                    diagnostic_owner: None,
                                })?,
                        )
                    }
                    (None, _) => {
                        if let GenericParamOwner::Trait(trait_) = owner
                            && offset == 1
                            && trait_default_is_closed_and_self_free(db, trait_, source_param_idx)
                            && let Some(explicit_domain) = param_schema(db, owner, self.basis(db))
                                .explicit_default_dependencies(db, index)
                            && let Ok(explicit_subst) =
                                CompleteSubst::new(explicit_domain, db, args[offset..].to_vec())
                        {
                            default_arg(db, owner, index, &explicit_subst, application)?
                        } else {
                            default_arg(db, owner, index, &subst, application)?
                        }
                    }
                };
                let Some(arg) = arg else { break };
                if !from_default && let Some(lowering_cx) = application.lowering_cx() {
                    lowering_cx.record_const_operand(db, arg, expected);
                }
                // Explicit eager const arguments must have the same identity
                // here as after TyId::app; later defaults capture this prefix.
                // Deferred metadata and omitted defaults stay unevaluated.
                let evaluate = application.evaluates()
                    || (!from_default && !arg.preserves_const_arg_metadata(db));
                let checked = check_argument_with_kind_unifier(
                    db,
                    arg,
                    formal.kind(db),
                    &kind_map,
                    &mut kind_unifier,
                    expected,
                    evaluate,
                )
                .map_err(|failure| GenericArgError {
                    index: source_param_idx,
                    from_default,
                    origin: failure.origin(),
                    cause: failure.into_cause(),
                    pending_args: None,
                    diagnostic_owner: None,
                });
                // Call probes, ADT and trait applications retain every argument, including
                // trailing defaults. Preserving a pending slot keeps the head
                // usable for matching against the other, rigid arguments.
                let arg = match checked {
                    Err(GenericArgError {
                        cause: cause @ InvalidCause::PendingDependency(..),
                        ..
                    }) if application.retains_pending_slot(owner) => {
                        if arg.has_pending(db) {
                            arg
                        } else {
                            TyId::invalid(db, cause)
                        }
                    }
                    other => other?,
                };
                args.push(arg);
            }
            if !kind_map.is_empty() && args.len() == params.len() {
                for (_, kv) in &kind_map {
                    if kind_unifier.unsolved(kv) {
                        if let Some(reason) = super::visitor::pending_reason(db, args.as_slice()) {
                            return Err(GenericArgError {
                                index: args.len().saturating_sub(offset + 1),
                                from_default: false,
                                origin: ArgumentFailureOrigin::Application,
                                cause: InvalidCause::PendingDependency(reason, None),
                                pending_args: Some(args[offset..].into()),
                                diagnostic_owner: None,
                            });
                        }
                        let given = args
                            .last()
                            .copied()
                            .unwrap_or_else(|| TyId::invalid(db, InvalidCause::Other));
                        return Err(GenericArgError {
                            index: args.len().saturating_sub(offset + 1),
                            from_default: false,
                            origin: ArgumentFailureOrigin::Application,
                            cause: InvalidCause::KindMismatch {
                                expected: Some(kind_unifier.resolve(kv)),
                                given,
                            },
                            pending_args: None,
                            diagnostic_owner: None,
                        });
                    }
                }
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
                let explicit_subst = if matches!(owner, GenericParamOwner::Trait(_)) && offset == 1
                {
                    let explicit_domain =
                        ParamDomainId::range(db, schema, offset, args.len() - offset);
                    CompleteSubst::new(explicit_domain, db, args[offset..].to_vec()).ok()
                } else {
                    None
                };
                for (index, &arg) in args.iter().enumerate().skip(first_default) {
                    if arg.flags(db).intersects(
                        TyFlags::HAS_PARAM
                            | TyFlags::HAS_VAR
                            | TyFlags::HAS_PROJECTION
                            | TyFlags::HAS_FAMILY,
                    ) || crate::analysis::ty::ty_lower::ty_needs_template_check(db, arg)
                    {
                        terms.push(arg);
                    }
                    let default_subst = match (owner, explicit_subst.as_ref()) {
                        (GenericParamOwner::Trait(trait_), Some(explicit_subst))
                            if trait_default_is_closed_and_self_free(
                                db,
                                trait_,
                                index - offset,
                            ) =>
                        {
                            explicit_subst
                        }
                        _ => &subst,
                    };
                    terms.extend(instantiate_formed_default_types(
                        db,
                        owner,
                        index - offset,
                        default_subst,
                    ));
                }
            });
            lowering_cx.record_formed_alias_apps(|alias_apps| {
                let schema = param_schema(db, owner, self.basis(db));
                let domain = ParamDomainId::prefix(db, schema, args.len());
                let subst = CompleteSubst::new(domain, db, args.clone())
                    .expect("the recorded prefix contains the arguments just completed");
                let explicit_subst = if matches!(owner, GenericParamOwner::Trait(_)) && offset == 1
                {
                    let explicit_domain =
                        ParamDomainId::range(db, schema, offset, args.len() - offset);
                    CompleteSubst::new(explicit_domain, db, args[offset..].to_vec()).ok()
                } else {
                    None
                };
                for index in first_default..args.len() {
                    let default_subst = match (owner, explicit_subst.as_ref()) {
                        (GenericParamOwner::Trait(trait_), Some(explicit_subst))
                            if trait_default_is_closed_and_self_free(
                                db,
                                trait_,
                                index - offset,
                            ) =>
                        {
                            explicit_subst
                        }
                        _ => &subst,
                    };
                    alias_apps.extend(instantiate_formed_default_alias_apps(
                        db,
                        owner,
                        index - offset,
                        default_subst,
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
    let default = match default {
        Err(error)
            if application.retains_pending_slot(owner)
                && matches!(error.cause(db), InvalidCause::PendingDependency(..)) =>
        {
            return Ok(Some(TyId::invalid(db, error.cause(db).clone())));
        }
        other => other,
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
            pending_args: None,
            diagnostic_owner: owned.then(|| {
                Box::new(DefaultDiagnosticOwner {
                    owner,
                    param: index,
                })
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

#[salsa::tracked(cycle_initial=trait_default_closed_cycle_initial)]
pub(crate) fn trait_default_closed_for_family<'db>(
    db: &'db dyn HirAnalysisDb,
    trait_: Trait<'db>,
    param_idx: usize,
) -> bool {
    let owner = GenericParamOwner::Trait(trait_);
    if has_forward_source_dependency(db, owner, param_idx) {
        return false;
    }
    let view = owner.param_view(db, param_idx);
    let has_default = match view.param {
        GenericParam::Type(param) => param.default_ty.is_some(),
        GenericParam::Const(param) => param.default.is_some(),
    };
    if !has_default {
        return false;
    }
    let mut visiting_owners = FxHashSet::default();
    visiting_owners.insert((owner, param_idx));
    let mut visitor = ClosedFamilyDefaultVisitor {
        db,
        cycle_visitor: CycleVisitor {
            db,
            visiting_owners,
            acyclic_owners: FxHashSet::default(),
            cyclic: false,
        },
        open: false,
    };
    visit_default(db, owner, param_idx, &mut visitor);
    !visitor.open
}

fn trait_default_closed_cycle_initial(
    _db: &dyn HirAnalysisDb,
    _id: salsa::Id,
    _trait: Trait<'_>,
    _param_idx: usize,
) -> bool {
    false
}

struct ClosedFamilyDefaultVisitor<'db> {
    db: &'db dyn HirAnalysisDb,
    cycle_visitor: CycleVisitor<'db>,
    open: bool,
}

impl<'db> Visitor<'db> for ClosedFamilyDefaultVisitor<'db> {
    fn visit_ty(&mut self, ctxt: &mut VisitorCtxt<'db, LazyTySpan<'db>>, ty: TypeId<'db>) {
        if self.open {
            return;
        }
        walk_type(self, ctxt, ty);
        if self.open {
            return;
        }
        if let TypeKind::TraitFamily(reference) = ty.data(self.db) {
            let Some(trait_ref) = reference.to_opt() else {
                self.open = true;
                return;
            };
            let Some(path) = trait_ref.path(self.db).to_opt() else {
                self.open = true;
                return;
            };
            let Some(target) = resolve_trait_path_definition(self.db, path, ctxt.scope()) else {
                self.open = true;
                return;
            };
            let supplied = explicit_trait_path_arg_count(self.db, path);
            self.cycle_visitor
                .visit_owner(GenericParamOwner::Trait(target), supplied);
            if self.cycle_visitor.cyclic {
                self.open = true;
            }
        }
    }

    fn visit_path(&mut self, ctxt: &mut VisitorCtxt<'db, LazyPathSpan<'db>>, path: PathId<'db>) {
        if self.open {
            return;
        }
        let self_ident = IdentId::make_self_ty(self.db);
        if path.root_ident(self.db) == Some(self_ident) {
            self.open = true;
            return;
        }
        if let Some(crate::analysis::name_resolution::NameResKind::Scope(ScopeId::Item(item))) =
            resolve_type_path_definition(self.db, path, ctxt.scope())
            && let Some(owner) = cycle_check_owner(item)
        {
            let supplied = explicit_trait_path_arg_count(self.db, path);
            self.cycle_visitor.visit_owner(owner, supplied);
            if self.cycle_visitor.cyclic {
                self.open = true;
                return;
            }
        }
        walk_path(self, ctxt, path);
    }
}

fn cycle_check_owner<'db>(item: ItemKind<'db>) -> Option<GenericParamOwner<'db>> {
    match item {
        ItemKind::TypeAlias(alias) => Some(GenericParamOwner::TypeAlias(alias)),
        ItemKind::Struct(struct_) => Some(GenericParamOwner::Struct(struct_)),
        ItemKind::Enum(enum_) => Some(GenericParamOwner::Enum(enum_)),
        _ => None,
    }
}

fn generic_param_has_default(param: &GenericParam<'_>) -> bool {
    match param {
        GenericParam::Type(param) => param.default_ty.is_some(),
        GenericParam::Const(param) => param.default.is_some(),
    }
}

fn trait_param_mentions_self<'db>(
    db: &'db dyn HirAnalysisDb,
    owner: GenericParamOwner<'db>,
    view: &GenericParamView<'db>,
) -> bool {
    struct SelfPathFinder<'db> {
        db: &'db dyn HirAnalysisDb,
        found: bool,
    }

    impl<'db> Visitor<'db> for SelfPathFinder<'db> {
        fn visit_ty(&mut self, ctxt: &mut VisitorCtxt<'db, LazyTySpan<'db>>, ty: TypeId<'db>) {
            if !self.found {
                walk_type(self, ctxt, ty);
            }
        }

        fn visit_path(
            &mut self,
            ctxt: &mut VisitorCtxt<'db, LazyPathSpan<'db>>,
            path: PathId<'db>,
        ) {
            if self.found {
                return;
            }
            let self_ident = IdentId::make_self_ty(self.db);
            if path.root_ident(self.db) == Some(self_ident) {
                self.found = true;
                return;
            }
            walk_path(self, ctxt, path);
        }
    }

    let mut finder = SelfPathFinder { db, found: false };
    if let GenericParam::Const(param) = &view.param
        && let Some(ty) = param.ty.to_opt()
    {
        let mut ctxt = VisitorCtxt::new(db, owner.scope(), view.span().into_const_param().ty());
        finder.visit_ty(&mut ctxt, ty);
    }
    if !finder.found {
        visit_default(db, owner, view.idx, &mut finder);
    }
    finder.found
}

struct CycleVisitor<'db> {
    db: &'db dyn HirAnalysisDb,
    visiting_owners: FxHashSet<(GenericParamOwner<'db>, usize)>,
    acyclic_owners: FxHashSet<(GenericParamOwner<'db>, usize)>,
    cyclic: bool,
}

impl<'db> CycleVisitor<'db> {
    fn visit_owner(&mut self, owner: GenericParamOwner<'db>, supplied_args: usize) {
        let key = (owner, supplied_args);
        if self.cyclic || self.acyclic_owners.contains(&key) {
            return;
        }
        if !self.visiting_owners.insert(key) {
            self.cyclic = true;
            return;
        }
        for view in owner.params(self.db) {
            // Like complete_args, stop before defaults beyond a missing required argument.
            if view.idx >= supplied_args && !generic_param_has_default(view.param) {
                break;
            }
            if let GenericParamOwner::Trait(trait_) = owner
                && view.idx >= supplied_args
            {
                // Completion stops at the first open trait default, so nested
                // trait-family cycle traversal must not walk past it.
                if has_forward_source_dependency(self.db, owner, view.idx)
                    || trait_param_mentions_self(self.db, owner, &view)
                    || trait_default_semantically_mentions_self(self.db, trait_, view.idx)
                {
                    break;
                }
            } else if has_forward_source_dependency(self.db, owner, view.idx) {
                continue;
            }
            if let GenericParam::Const(param) = view.param
                && let Some(ty) = param.ty.to_opt()
            {
                let mut ctxt =
                    VisitorCtxt::new(self.db, owner.scope(), view.span().into_const_param().ty());
                self.visit_ty(&mut ctxt, ty);
                if self.cyclic {
                    break;
                }
            }
            if view.idx >= supplied_args {
                visit_default(self.db, owner, view.idx, self);
                if self.cyclic {
                    break;
                }
            }
        }
        if !self.cyclic
            && let GenericParamOwner::TypeAlias(alias) = owner
            && let Some(target_ty) = alias.type_ref(self.db).to_opt()
        {
            let mut ctxt = VisitorCtxt::new(self.db, alias.scope(), alias.span().ty());
            self.visit_ty(&mut ctxt, target_ty);
        }
        self.visiting_owners.remove(&key);
        if !self.cyclic {
            self.acyclic_owners.insert(key);
        }
    }
}

impl<'db> Visitor<'db> for CycleVisitor<'db> {
    fn visit_ty(&mut self, ctxt: &mut VisitorCtxt<'db, LazyTySpan<'db>>, ty: TypeId<'db>) {
        if self.cyclic {
            return;
        }
        if let TypeKind::TraitFamily(reference) = ty.data(self.db) {
            let Some(path) = reference.to_opt().and_then(|tr| tr.path(self.db).to_opt()) else {
                self.cyclic = true;
                return;
            };
            let Some(next) = resolve_trait_path_definition(self.db, path, ctxt.scope()) else {
                self.cyclic = true;
                return;
            };
            let supplied = explicit_trait_path_arg_count(self.db, path);
            self.visit_owner(GenericParamOwner::Trait(next), supplied);
            if self.cyclic {
                return;
            }
        }
        walk_type(self, ctxt, ty);
    }

    fn visit_path(&mut self, ctxt: &mut VisitorCtxt<'db, LazyPathSpan<'db>>, path: PathId<'db>) {
        if self.cyclic {
            return;
        }
        if let Some(crate::analysis::name_resolution::NameResKind::Scope(ScopeId::Item(item))) =
            resolve_type_path_definition(self.db, path, ctxt.scope())
            && let Some(owner) = cycle_check_owner(item)
        {
            let supplied = explicit_trait_path_arg_count(self.db, path);
            self.visit_owner(owner, supplied);
            if self.cyclic {
                return;
            }
        }
        walk_path(self, ctxt, path);
    }
}

fn mentions_trait_self<'db>(
    db: &'db dyn HirAnalysisDb,
    trait_: Trait<'db>,
    param_idx: usize,
    ty: TyId<'db>,
) -> bool {
    struct SelfFinder<'db> {
        db: &'db dyn HirAnalysisDb,
        trait_: Trait<'db>,
        param_idx: usize,
        found: bool,
    }

    impl<'db> TyVisitor<'db> for SelfFinder<'db> {
        fn db(&self) -> &'db dyn HirAnalysisDb {
            self.db
        }

        fn visit_param(&mut self, param: &TyParam<'db>) {
            if param.owner == self.trait_.scope() && param.idx == 0 {
                self.found = true;
            }
        }

        fn visit_const_ty(&mut self, value: &ConstTyId<'db>) {
            walk_const_ty(self, value);
            // Identity captures have no substitution values for walk_const_ty to visit.
            if !self.found
                && let ConstTyData::UnEvaluated {
                    body,
                    capture: ConstCaptureEnv::Identity(domain),
                    ..
                } = value.data(self.db)
                && domain.owner() == GenericParamOwner::Trait(self.trait_)
            {
                self.found = const_body_mentions_trait_self(
                    self.db,
                    self.trait_,
                    self.param_idx,
                    *body,
                    value.ty(self.db),
                );
            }
        }

        fn visit_const_param(&mut self, param: &TyParam<'db>, const_ty_ty: TyId<'db>) {
            self.visit_param(param);
            self.visit_ty(const_ty_ty);
        }
    }

    let mut finder = SelfFinder {
        db,
        trait_,
        param_idx,
        found: false,
    };
    ty.visit_with(&mut finder);
    finder.found
}

fn trait_default_semantically_mentions_self<'db>(
    db: &'db dyn HirAnalysisDb,
    trait_: Trait<'db>,
    param_idx: usize,
) -> bool {
    let owner = GenericParamOwner::Trait(trait_);
    match generic_default(db, owner, param_idx) {
        Ok(Some(GenericDefault::Type {
            ty,
            formed_types,
            formed_alias_apps,
        })) => {
            mentions_trait_self(db, trait_, param_idx, *ty.skip_binder())
                || formed_types
                    .skip_binder()
                    .iter()
                    .any(|&t| mentions_trait_self(db, trait_, param_idx, t))
                || formed_alias_apps
                    .skip_binder()
                    .iter()
                    .flat_map(|app| &app.args)
                    .any(|&t| mentions_trait_self(db, trait_, param_idx, t))
        }
        Ok(Some(GenericDefault::Const { value, expected })) => {
            if mentions_trait_self(db, trait_, param_idx, *expected.skip_binder()) {
                return true;
            }
            const_body_mentions_trait_self(db, trait_, param_idx, *value, *expected.skip_binder())
        }
        Ok(None) | Err(_) => true,
    }
}

// Resolve simple paths directly so self-referential defaults do not trigger
// body inference while their family arguments are still being completed.
fn const_body_mentions_trait_self<'db>(
    db: &'db dyn HirAnalysisDb,
    trait_: Trait<'db>,
    param_idx: usize,
    value: Body<'db>,
    expected: TyId<'db>,
) -> bool {
    let owner = GenericParamOwner::Trait(trait_);
    if let Partial::Present(crate::hir_def::Expr::Path(path)) = value.expr(db).data(db, value)
        && let Some(path) = path.to_opt()
    {
        let assumptions = super::const_ty::assumptions_for_body(db, value);
        if let Ok(resolved) = crate::analysis::name_resolution::path_resolver::resolve_path(
            db,
            path,
            value.scope(),
            assumptions,
            true,
        ) {
            return match resolved {
                crate::analysis::name_resolution::path_resolver::PathRes::TraitConst(
                    recv_ty,
                    inst,
                    _,
                ) => {
                    mentions_trait_self(db, trait_, param_idx, recv_ty)
                        || inst
                            .args(db)
                            .iter()
                            .any(|&arg| mentions_trait_self(db, trait_, param_idx, arg))
                        || inst
                            .assoc_type_bindings(db)
                            .values()
                            .any(|&ty| mentions_trait_self(db, trait_, param_idx, ty))
                }
                crate::analysis::name_resolution::path_resolver::PathRes::InherentConst(
                    recv_ty,
                    _,
                    _,
                ) => mentions_trait_self(db, trait_, param_idx, recv_ty),
                crate::analysis::name_resolution::path_resolver::PathRes::Ty(ty)
                | crate::analysis::name_resolution::path_resolver::PathRes::TyAlias(_, ty, _) => {
                    mentions_trait_self(db, trait_, param_idx, ty)
                }
                _ => false,
            };
        }
        return false;
    }
    let Some(deps) = const_body_parameter_dependencies(db, value, expected, owner, None) else {
        return false;
    };
    let self_key = param_schema(db, owner, ParamBasis::Full)
        .keys(db)
        .first()
        .copied();
    self_key.is_some_and(|key| deps.contains(&key))
}

fn trait_default_is_closed_and_self_free<'db>(
    db: &'db dyn HirAnalysisDb,
    trait_: Trait<'db>,
    param_idx: usize,
) -> bool {
    *trait_default_closed_for_family(db, trait_, param_idx)
        && !trait_default_semantically_mentions_self(db, trait_, param_idx)
}

/// Completes the longest contiguous prefix of omitted parameters of `trait_`
/// whose defaults do not depend on the family subject (`Self`), so closed
/// defaults are resolved where a family is written while subject-dependent
/// defaults remain open until the family is applied.
pub(crate) fn complete_closed_family_defaults<'db>(
    db: &'db dyn HirAnalysisDb,
    trait_: Trait<'db>,
    lowering_cx: &LoweringContext<'db>,
    args: &mut Vec<TyId<'db>>,
) {
    let set = trait_.param_set(db);
    let offset = set.offset_to_explicit_params_position(db);
    if offset != 1 {
        return;
    }
    let owner = GenericParamOwner::Trait(trait_);
    let schema = param_schema(db, owner, set.basis(db));
    let total_explicit = set.explicit_param_count(db);
    if args.len() >= total_explicit {
        return;
    }
    let mut unifier = ArgumentKinds::Written(Default::default());
    let kind_map: super::ty_def::KindSubst<'db> = super::ty_lower::owner_kind_params(db, owner)
        .into_iter()
        .map(|param| (param, unifier.fresh_var()))
        .collect();
    let initial_len = args.len();
    let params = set.params(db);
    let mut completed_prefix = Vec::with_capacity(total_explicit);

    for (param_idx, &arg) in args.iter().enumerate() {
        let Some(&formal) = params.get(offset + param_idx) else {
            return;
        };
        let index = SourceParamIndex(param_idx);
        let Some(domain) = schema.explicit_default_dependencies(db, index) else {
            return;
        };
        let Ok(subst) = CompleteSubst::new(domain, db, completed_prefix.clone()) else {
            return;
        };
        let Ok(expected) =
            const_parameter_expectation(db, formal, ParameterSubst::Complete(&subst))
        else {
            return;
        };
        let evaluate = !arg.preserves_const_arg_metadata(db);
        let Ok(checked) = check_argument_with_kind_unifier(
            db,
            arg,
            formal.kind(db),
            &kind_map,
            &mut unifier,
            expected,
            evaluate,
        ) else {
            return;
        };
        completed_prefix.push(checked);
    }

    let deferred_cx = LoweringContext::deferred();
    let application = DefaultApplication::StructuralMetadata(&deferred_cx);
    for param_idx in initial_len..total_explicit {
        if !trait_default_is_closed_and_self_free(db, trait_, param_idx) {
            break;
        }
        let Some(&formal) = params.get(offset + param_idx) else {
            break;
        };
        let index = SourceParamIndex(param_idx);
        let Some(domain) = schema.explicit_default_dependencies(db, index) else {
            break;
        };
        let Ok(subst) = CompleteSubst::new(domain, db, completed_prefix.clone()) else {
            break;
        };
        let Ok(expected) =
            const_parameter_expectation(db, formal, ParameterSubst::Complete(&subst))
        else {
            break;
        };
        let Ok(Some(arg)) = default_arg(db, owner, index, &subst, application) else {
            break;
        };
        let Ok(checked) = check_argument_with_kind_unifier(
            db,
            arg,
            formal.kind(db),
            &kind_map,
            &mut unifier,
            expected,
            false,
        ) else {
            break;
        };
        completed_prefix.push(checked);
        args.push(checked);
    }

    if args.len() > initial_len {
        lowering_cx.record_formed_types(|terms| {
            let domain = ParamDomainId::range(db, schema, offset, completed_prefix.len());
            if let Ok(subst) = CompleteSubst::new(domain, db, completed_prefix.clone()) {
                for (index, &arg) in args.iter().enumerate().skip(initial_len) {
                    if arg.flags(db).intersects(
                        TyFlags::HAS_PARAM
                            | TyFlags::HAS_VAR
                            | TyFlags::HAS_PROJECTION
                            | TyFlags::HAS_FAMILY,
                    ) || crate::analysis::ty::ty_lower::ty_needs_template_check(db, arg)
                    {
                        terms.push(arg);
                    }
                    terms.extend(instantiate_formed_default_types(db, owner, index, &subst));
                }
            }
        });
        lowering_cx.record_formed_alias_apps(|alias_apps| {
            let domain = ParamDomainId::range(db, schema, offset, completed_prefix.len());
            if let Ok(subst) = CompleteSubst::new(domain, db, completed_prefix.clone()) {
                for index in initial_len..args.len() {
                    alias_apps.extend(instantiate_formed_default_alias_apps(
                        db, owner, index, &subst,
                    ));
                }
            }
        });
    }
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

fn instantiate_formed_default_alias_apps<'db>(
    db: &'db dyn HirAnalysisDb,
    owner: GenericParamOwner<'db>,
    index: usize,
    subst: &CompleteSubst<'db>,
) -> Vec<super::ty_lower::FormedAliasApp<'db>> {
    let Ok(Some(GenericDefault::Type {
        formed_alias_apps, ..
    })) = generic_default(db, owner, index)
    else {
        return Vec::new();
    };
    match formed_alias_apps.clone().instantiate_subst(db, subst) {
        Ok(apps) => apps,
        Err(SubstError::InvalidDomain(_)) => Vec::new(),
        Err(_) => {
            let available = ParameterSubst::Complete(subst);
            formed_alias_apps
                .skip_binder()
                .iter()
                .filter_map(|app| {
                    let args = app
                        .args
                        .iter()
                        .map(|&ty| available.apply(db, ty))
                        .collect::<Result<Vec<_>, _>>()
                        .ok()?;
                    Some(super::ty_lower::FormedAliasApp {
                        alias: app.alias,
                        args,
                    })
                })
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
    let capture = if subst.domain().start(db) == 0 {
        ConstCaptureEnv::bound(db, owner, Some(index), subst.values().to_vec())
    } else {
        let full_schema = ParamSchemaId::full(db, owner);
        let domain = ParamDomainId::range(
            db,
            full_schema,
            subst.domain().start(db),
            subst.domain().len(db),
        );
        ConstCaptureEnv::from_subst(
            db,
            CompleteSubst::new(domain, db, subst.values().to_vec())
                .expect("complete const capture"),
        )
    };
    let value = ConstTyId::unevaluated(
        db,
        Partial::Present(value),
        Some(template_ty),
        Some(expected),
        capture,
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
        if let Some(name) = path.root_ident(self.db) {
            let query = EarlyNameQueryId::new(self.db, name, ctxt.scope(), QueryDirective::new());
            for res in resolve_query(self.db, query).iter_ok() {
                if let NameResKind::Scope(ScopeId::GenericParam(item, idx)) = res.kind
                    && GenericParamOwner::from_item_opt(item) == Some(self.owner)
                {
                    self.indices.push(usize::from(idx));
                }
            }
        }
        // Includes qualified receivers and generic arguments on every segment,
        // as well as const bodies nested inside a type.
        walk_path(self, ctxt, path);
    }
}

/// Parameters referenced by the operands that inference selected for this
/// constant. The template contains the arguments consumed by lowering before
/// alias expansion and const folding, alongside the resolved body references.
#[salsa::tracked(returns(ref), cycle_initial=const_body_parameter_dependencies_cycle)]
pub(crate) fn const_body_parameter_dependencies<'db>(
    db: &'db dyn HirAnalysisDb,
    body: Body<'db>,
    expected: TyId<'db>,
    owner: GenericParamOwner<'db>,
    named: Option<Const<'db>>,
) -> Option<Vec<ParamKey<'db>>> {
    let body_owner = named.map_or(
        BodyOwner::AnonConstBody { body, expected },
        BodyOwner::Const,
    );
    let (diags, typed) = infer_body(db, body_owner);
    if typed.body() != Some(body)
        || typed.result_ty().has_invalid(db)
        || !diags_allow_evaluation(db, diags)
    {
        return None;
    }
    let mut collector = ConstBodyDependencies {
        db,
        schema: param_schema(db, owner, ParamBasis::Full),
        keys: Default::default(),
        seen: Default::default(),
        unavailable: false,
    };
    typed.const_dependency_operands().visit_with(&mut collector);
    typed.result_ty().visit_with(&mut collector);
    for (expr, _) in body.exprs(db).iter() {
        typed.expr_ty(db, expr).visit_with(&mut collector);
        if let Some(callable) = typed.callable_expr(expr) {
            callable.generic_args().visit_with(&mut collector);
            if let Some(inst) = callable.trait_inst() {
                inst.visit_with(&mut collector);
            }
        }
        match typed.expr_const_ref(expr) {
            Some(ConstRef::TraitConst { use_, .. }) => use_.inst().visit_with(&mut collector),
            Some(ConstRef::InherentConst(use_)) => use_.receiver_ty().visit_with(&mut collector),
            Some(ConstRef::Const(const_)) => collector.visit_named_const(const_),
            None => {}
        }
        if let Some(ValuePathRef::TypeConst(ty)) = typed.value_path_ref(expr) {
            ty.visit_with(&mut collector);
        }
    }
    for (pat, _) in body.pats(db).iter() {
        typed.pat_ty(db, pat).visit_with(&mut collector);
    }
    (!collector.unavailable).then(|| collector.keys.into_iter().collect())
}

fn const_body_parameter_dependencies_cycle<'db>(
    _db: &'db dyn HirAnalysisDb,
    _: salsa::Id,
    _body: Body<'db>,
    _expected: TyId<'db>,
    _owner: GenericParamOwner<'db>,
    _named: Option<Const<'db>>,
) -> Option<Vec<ParamKey<'db>>> {
    None
}

struct ConstBodyDependencies<'db> {
    db: &'db dyn HirAnalysisDb,
    schema: ParamSchemaId<'db>,
    keys: common::indexmap::IndexSet<ParamKey<'db>>,
    seen: FxHashSet<TyId<'db>>,
    unavailable: bool,
}

impl<'db> ConstBodyDependencies<'db> {
    fn visit_named_const(&mut self, const_: Const<'db>) {
        if matches!(const_.scope().parent_item(self.db), Some(ItemKind::Body(_)))
            && let Some(body) = const_.body(self.db).to_opt()
        {
            if let Some(keys) = const_body_parameter_dependencies(
                self.db,
                body,
                const_.ty(self.db),
                self.schema.owner(self.db),
                Some(const_),
            ) {
                self.keys.extend(keys.iter().copied());
            } else {
                self.unavailable = true;
            }
        }
    }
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

    fn visit_const_ty(&mut self, value: &ConstTyId<'db>) {
        match value.data(self.db) {
            ConstTyData::UnEvaluated {
                body,
                ty,
                template_ty,
                const_def,
                capture,
                ..
            } => {
                value.ty(self.db).visit_with(self);
                if let Some(const_) = const_def {
                    self.visit_named_const(*const_);
                    return;
                }
                let owner = match capture {
                    ConstCaptureEnv::Identity(domain) => domain.owner(),
                    ConstCaptureEnv::Bound(subst) => subst.domain().schema(self.db).owner(self.db),
                    ConstCaptureEnv::Empty => return,
                };
                let Some(keys) = template_ty.or(*ty).and_then(|expected| {
                    const_body_parameter_dependencies(self.db, *body, expected, owner, None)
                        .as_ref()
                }) else {
                    self.unavailable = true;
                    return;
                };
                if let ConstCaptureEnv::Bound(subst) = capture {
                    for &key in keys {
                        if let Some(arg) = subst.get(self.db, key) {
                            arg.visit_with(self);
                        }
                    }
                } else {
                    self.keys.extend(keys.iter().copied());
                }
            }
            ConstTyData::Computation { description, .. } => {
                value.ty(self.db).visit_with(self);
                description.visit_with(self);
            }
            ConstTyData::Abstract(expr, ty) => match expr.data(self.db) {
                ConstExpr::TraitConst(use_) => {
                    ty.visit_with(self);
                    use_.inst().visit_with(self);
                }
                ConstExpr::InherentConst(use_) => {
                    ty.visit_with(self);
                    use_.receiver_ty().visit_with(self);
                }
                _ => walk_const_ty(self, value),
            },
            _ => walk_const_ty(self, value),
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
    fn recorded_const_operands_preserve_formal_identity() {
        for (later, binding, expected_indices) in [
            ("const M: usize = 4", "let _: [u8; {1}] = [0]", &[0][..]),
            (
                "const M: usize = 4",
                "let _: ByteOf<trait FixedN<{M}>> = 0",
                &[0, 1][..],
            ),
            (
                "const M: usize = 4",
                "let _: String<{ if true { 1 } else { M } }> = \"x\"",
                &[0, 1][..],
            ),
            ("STEP = u8", "let _: Byte<STEP> = 0", &[0][..]),
        ] {
            let mut db = HirAnalysisTestDb::default();
            let source = format!(
                r#"
trait Bar {{}}
struct Arr<const N: usize> {{}}
const STEP: usize = 1
type Byte<const K: usize> = u8
trait FixedN<const K: usize> {{}}
type ByteOf<P: * -> Constraint> = u8
trait T<const N: usize, {later}>
    where Arr<{{
        var i: usize = 0
        while i < N {{
            {binding}
            i += 1
        }}
        i
    }}>: Bar
{{}}
"#,
            );
            let file = db.new_stand_alone(Utf8PathBuf::from("const_body_dependencies.fe"), &source);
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
            let dependencies = const_body_parameter_dependencies(
                &db,
                *body,
                template_ty.or(*ty).unwrap(),
                owner,
                None,
            )
            .as_ref()
            .unwrap_or_else(|| panic!("no dependency template for {binding}"));
            let expected: FxHashSet<_> = expected_indices
                .iter()
                .map(|&index| ParamKey::Source {
                    owner,
                    index: SourceParamIndex(index),
                })
                .collect();
            assert_eq!(
                dependencies.iter().copied().collect::<FxHashSet<_>>(),
                expected,
                "{binding}"
            );
        }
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
            error.diagnostic_owner.as_deref(),
            Some(&DefaultDiagnosticOwner {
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

    #[test]
    fn self_free_const_call_default_preserves_supertrait_context() {
        let mut db = HirAnalysisTestDb::default();
        let file = db.new_stand_alone(
            Utf8PathBuf::from("self_free_const_call_default.fe"),
            r#"
const fn four() -> usize { 4 }
trait Marker {}
trait Tr<const N: usize = { four() }>: Marker {}
struct Fam<P: * -> Constraint> {}

fn require_four<X: Tr<4>>() {}
fn ordinary<X: Tr>() { require_four<X>() }
fn same(x: Fam<trait Tr>) -> Fam<trait Tr<4>> { x }
"#,
        );
        let (module, _) = db.top_mod(file);
        db.assert_no_diags(module);
    }

    #[test]
    fn self_free_const_default_on_trait_with_supertrait_projects_assumptions() {
        let mut db = HirAnalysisTestDb::default();
        let file = db.new_stand_alone(
            Utf8PathBuf::from("self_free_const_default_supertrait.fe"),
            r#"
trait Marker {}
trait HasLen {
    const LEN: usize
}
struct Four {}
impl HasLen for Four {
    const LEN: usize = 4
}
trait Tr<T: HasLen, const N: usize = T::LEN>: Marker {}

fn use_concrete<X: Tr<Four>>() {}
fn use_generic<T: HasLen, X: Tr<T>>() {}
"#,
        );
        let (module, _) = db.top_mod(file);
        db.assert_no_diags(module);
    }

    #[test]
    fn assoc_type_binding_does_not_count_as_positional_arg_in_default_cycle_check() {
        let mut db = HirAnalysisTestDb::default();
        let file = db.new_stand_alone(
            Utf8PathBuf::from("assoc_binding_recursive_default.fe"),
            r#"
struct Fam<P: * -> Constraint> {}
trait Rec<T = Fam<trait Rec<Item = u8>>> {
    type Item
}
fn use_rec<X: Rec>() {}
"#,
        );
        let (module, _) = db.top_mod(file);
        let rec = module
            .all_traits(&db)
            .iter()
            .copied()
            .find(|tr| tr.name(&db).to_opt().is_some_and(|n| n.data(&db) == "Rec"))
            .expect("Rec trait");
        assert!(
            !trait_default_is_closed_and_self_free(&db, rec, 0),
            "assoc type binding must not satisfy positional param T"
        );
        let _ = db.run_on_top_mod(module);
    }

    #[test]
    fn first_const_default_selecting_method_through_self_bound_stays_open() {
        let mut db = HirAnalysisTestDb::default();
        let file = db.new_stand_alone(
            Utf8PathBuf::from("first_const_default_self_bound.fe"),
            r#"
trait Len<S> {
    const fn len() -> usize
}
struct Fixed {}
trait Tr<const N: usize = { Fixed::len() }> where Fixed: Len<Self> {}
"#,
        );
        let (module, _) = db.top_mod(file);
        // Skip assert_no_diags because Fixed: Len<Self> triggers ConcreteTypeBound.
        let tr = module
            .all_traits(&db)
            .iter()
            .copied()
            .find(|tr| tr.name(&db).to_opt().is_some_and(|n| n.data(&db) == "Tr"))
            .expect("Tr trait");
        assert!(!trait_default_is_closed_and_self_free(&db, tr, 0));

        let mut args = Vec::new();
        complete_closed_family_defaults(&db, tr, &LoweringContext::new(), &mut args);
        assert!(args.is_empty(), "N must stay open until Self is known");
    }

    #[test]
    fn kind_polymorphic_family_completes_closed_default() {
        let mut db = HirAnalysisTestDb::default();
        let file = db.new_stand_alone(
            "kind_default.fe".into(),
            "trait F<kind K, A: (K), B = u8> {}",
        );
        let (module, _) = db.top_mod(file);
        let mut args = vec![TyId::bool(&db)];
        complete_closed_family_defaults(
            &db,
            module.all_traits(&db)[0],
            &LoweringContext::new(),
            &mut args,
        );
        assert_eq!(args.len(), 2);
        assert_eq!(args[1].pretty_print(&db), "u8");
    }

    #[test]
    fn const_default_selecting_assoc_const_through_self_bound_is_not_self_free() {
        let mut db = HirAnalysisTestDb::default();
        let file = db.new_stand_alone(
            Utf8PathBuf::from("const_default_self_bound_assoc_const.fe"),
            r#"
trait HasLen<S> {
    const LEN: usize
}
struct Four {}
impl<S> HasLen<S> for Four {
    const LEN: usize = 4
}
trait Tr<T: HasLen<Self>, const N: usize = T::LEN> {}

fn use_concrete<X: Tr<Four>>() {}
fn use_generic<T, X: Tr<T>>() where T: HasLen<X> {}
"#,
        );
        let (module, _) = db.top_mod(file);
        let tr = module
            .all_traits(&db)
            .iter()
            .copied()
            .find(|tr| tr.name(&db).to_opt().is_some_and(|n| n.data(&db) == "Tr"))
            .expect("Tr trait");
        assert!(
            !trait_default_is_closed_and_self_free(&db, tr, 1),
            "const default T::LEN under T: HasLen<Self> depends on Self"
        );
        db.assert_no_diags(module);
    }

    #[test]
    fn array_default_selecting_assoc_const_through_self_bound_is_not_self_free() {
        let mut db = HirAnalysisTestDb::default();
        let file = db.new_stand_alone(
            Utf8PathBuf::from("array_default_self_bound_assoc_const.fe"),
            r#"
trait HasLen<S> {
    const LEN: usize
}
struct Four {}
impl<S> HasLen<S> for Four {
    const LEN: usize = 4
}
trait Tr<T: HasLen<Self>, A = [u8; T::LEN]> {}

fn use_concrete<X: Tr<Four>>() {}
fn use_generic<T, X: Tr<T>>() where T: HasLen<X> {}
"#,
        );
        let (module, _) = db.top_mod(file);
        let tr = module
            .all_traits(&db)
            .iter()
            .copied()
            .find(|tr| tr.name(&db).to_opt().is_some_and(|n| n.data(&db) == "Tr"))
            .expect("Tr trait");
        assert!(
            !trait_default_is_closed_and_self_free(&db, tr, 1),
            "array length T::LEN under T: HasLen<Self> depends on Self"
        );
        db.assert_no_diags(module);
    }

    #[test]
    fn qualified_trait_self_default_is_closed() {
        let mut db = HirAnalysisTestDb::default();
        let file = db.new_stand_alone(
            Utf8PathBuf::from("qualified_trait_self_default.fe"),
            r#"
trait Base {}
trait Outer<P: * -> Constraint = trait Base::Self> {}
struct Fam<P: * -> Constraint> {}
fn same(x: Fam<trait Outer>) -> Fam<trait Outer<trait Base>> {
    x
}
"#,
        );
        let (module, _) = db.top_mod(file);
        db.assert_no_diags(module);
    }

    #[test]
    fn nested_cycle_traversal_stops_at_semantically_open_default() {
        let mut db = HirAnalysisTestDb::default();
        let file = db.new_stand_alone(
            Utf8PathBuf::from("nested_cycle_stops_at_semantic_self_default.fe"),
            r#"
trait Get<S> {
    type Out
}
struct U {}
impl<S> Get<S> for U {
    type Out = u8
}
struct Fam<P: * -> Constraint> {}
trait B<X: Get<Self>, Y = X::Out, Z = Fam<trait A>> {}
trait A<T = Fam<trait B<U>>> {}

fn same(x: Fam<trait A>) -> Fam<trait A<Fam<trait B<U>>>> {
    x
}
"#,
        );
        let (module, _) = db.top_mod(file);
        let trait_a = module
            .all_traits(&db)
            .iter()
            .copied()
            .find(|tr| tr.name(&db).to_opt().is_some_and(|n| n.data(&db) == "A"))
            .expect("A trait");
        assert!(
            trait_default_is_closed_and_self_free(&db, trait_a, 0),
            "A's default should be closed because B's Y is semantically open"
        );
        db.assert_no_diags(module);
    }
}
