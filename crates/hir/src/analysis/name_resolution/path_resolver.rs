use crate::core::hir_def::{GenericArg, TypeMode};
use crate::hir_def::{CallableDef, Func};
use crate::{
    core::hir_def::{
        Const, Enum, EnumVariant, GenericArgListId, GenericParamOwner, IdentId, Impl, ImplTrait,
        ItemKind, Partial, PathId, PathKind, Trait, TypeBound, TypeId, TypeKind, VariantKind,
        scope_graph::ScopeId,
    },
    core::semantic::trait_self_predicate,
    span::{DynLazySpan, path::LazyPathSpan, types::LazyTySpan},
};
use common::indexmap::{IndexMap, IndexSet};
use either::Either;
use rustc_hash::FxHashMap;
use smallvec::{SmallVec, smallvec};
use std::iter::successors;
use thin_vec::ThinVec;

use super::{
    EarlyNameQueryId, ExpectedPathKind, NameDomain,
    diagnostics::PathResDiag,
    is_scope_nameable_by_plain_path, is_scope_visible_from,
    method_selection::{
        MethodCandidate, MethodSelectionError, PendingReceiver, pending_impl_match,
        select_method_candidate_with_observations,
    },
    name_resolver::{NameRes, NameResBucket, NameResKind, NameResolutionError},
    resolve_query,
    traits_in_scope::{
        trait_visibility_is_pending, traits_available_for_selection, visible_candidates,
    },
    visibility_checker::is_ty_visible_from,
};
use crate::analysis::{
    HirAnalysisDb,
    name_resolution::QueryDirective,
    ty::{
        adt_def::AdtRef,
        binder::Binder,
        canonical::Canonicalized,
        const_ty::{ConstBodyLowering, ConstructorUse, LoweringContext},
        diagnostics::{RevealedBy, TyDiagCollection, TyLowerDiag},
        fold::TyFoldable as _,
        generic_defaults::{DefaultApplication, visit_trait_default_types},
        method_table::{MethodProbe, probe_method},
        normalize::normalize_from_assumptions_with_observations,
        scratch::MaterializedCx,
        trait_def::{
            AssocBinding, ImplementorId, ImplementorOrigin, TraitInstId,
            impls_for_ty_with_satisfied_constraints_with_observations,
            resolve_trait_impl_instance_with_observations,
        },
        trait_lower::{
            TraitRefLowerError, complete_candidate_impl_assoc_ty_with_observations,
            complete_impl_assoc_ty_with_observations,
            lower_candidate_impl_assoc_ty_with_observations,
            lower_checked_impl_assoc_ty_with_observations, lower_trait_ref,
            lower_trait_ref_impl_with_minter, lower_trait_ref_with_minter,
            pending_trait_can_compete_with_observations,
        },
        trait_resolution::{
            GoalSatisfiability, PendingReason, PredicateListId, Selection, TraitSolveCx,
            assoc_type_implied_supertrait_bounds_with_observations,
            constraint::collect_constraints, explicit_trait_ref_arg_count,
        },
        ty_def::{
            ArgumentFailureOrigin, AssocTy, InvalidCause, Kind, ShapeMode, TyBase, TyData, TyFlags,
            TyId,
        },
        ty_error::{emit_invalid_ty_error, first_invalid_ty_cause},
        ty_lower::{
            TyAlias, collect_generic_params, lower_generic_arg_list,
            lower_generic_arg_list_reporting, lower_hir_ty_with_minter, lower_type_alias,
            lower_type_alias_deferred, lower_type_position_path,
        },
        unify::UnificationTable,
    },
};

pub type PathResolutionResult<'db, T> = Result<T, PathResError<'db>>;

#[derive(Debug, Clone, PartialEq, Eq, Hash, salsa::SalsaValue)]
pub struct PathResError<'db> {
    pub kind: PathResErrorKind<'db>,
    pub failed_at: PathId<'db>,
}

#[derive(Debug, Clone, PartialEq, Eq, Hash, salsa::SalsaValue)]
pub enum PathResErrorKind<'db> {
    PendingDependency(crate::hir_def::Mod<'db>),
    /// An unsettled import or impl could change the selected associated item.
    PendingMember(PendingReason),
    /// The name is not found.
    NotFound {
        parent: Option<PathRes<'db>>,
        bucket: NameResBucket<'db>,
    },

    /// The name is invalid in parsing. Basically, no need to report it because
    /// the error is already emitted from parsing phase.
    ParseError,

    /// A generic argument written on the path is invalid, and its error is
    /// already reported where it's written.
    InvalidGenericArg,

    /// The family written in a trait argument must report its own failures.
    InvalidFamilyArg,

    /// The name is found, but it's ambiguous.
    Ambiguous(ThinVec<NameRes<'db>>),

    /// The associated type is ambiguous.
    AmbiguousAssociatedType {
        name: IdentId<'db>,
        candidates: ThinVec<(TraitInstId<'db>, TyId<'db>)>,
    },

    AmbiguousAssociatedConst {
        name: IdentId<'db>,
        trait_insts: ThinVec<TraitInstId<'db>>,
    },

    InfiniteBoundRecursion {
        context: &'static str,
    },

    /// The name is found, but it can't be used in the middle of a use path.
    InvalidPathSegment(PathRes<'db>),

    /// Type component of a qualified path failed to resolve.
    QualifiedTypeType(Box<PathResolutionResult<'db, PathRes<'db>>>),

    /// Trait component of a qualified path failed to resolve.
    QualifiedTypeTrait(Box<PathResolutionResult<'db, PathRes<'db>>>),

    /// The definition conflicts with other definitions.
    Conflict(ThinVec<DynLazySpan<'db>>),

    ArgNumMismatch {
        expected: usize,
        given: usize,
    },
    ArgKindMisMatch {
        expected: Kind<'db>,
        given: TyId<'db>,
    },
    AssocArgKindMismatch {
        expected: Kind<'db>,
        given: TyId<'db>,
    },
    ArgTypeMismatch {
        expected: Option<TyId<'db>>,
        given: Option<TyId<'db>>,
    },
    /// A trait argument failed compile-time evaluation; it is reported as
    /// that fault, from the reference when only an applied default reveals it.
    InvalidTraitArg {
        arg: TyId<'db>,
        applied_default: bool,
    },

    /// A computed or qualified receiver type failed evaluation; report its
    /// underlying diagnostic instead of a secondary missing-member error.
    InvalidReceiverType(TyId<'db>),

    /// A path written in a type argument or associated type binding of a
    /// trait path, the `nth` that `find_written_path` visits there, names
    /// no type where it is written: `Ok` with what it names instead, `Err`
    /// with why it does not resolve.
    ///
    /// With `into_families`, the walk also visits the types written in the
    /// trait arguments and bindings of a family; without it, a family is left
    /// to the check of the written type, which visits it once.
    TraitGenericArgType {
        arg_idx: usize,
        nth: usize,
        into_families: bool,
        result: Box<PathResolutionResult<'db, PathRes<'db>>>,
    },

    MethodSelection(MethodSelectionError<'db>),
}

impl<'db> PathResError<'db> {
    pub fn new(kind: PathResErrorKind<'db>, failed_at: PathId<'db>) -> Self {
        Self { kind, failed_at }
    }
    pub fn parse_err(path: PathId<'db>) -> Self {
        Self::new(PathResErrorKind::ParseError, path)
    }

    /// Whether this error is about the path's names or how many arguments it
    /// writes, whatever those arguments are. A name that's looked up in a type
    /// its arguments made invalid isn't, and neither is a trait rejecting them.
    pub(crate) fn is_independent_of_args(&self, db: &'db dyn HirAnalysisDb) -> bool {
        match &self.kind {
            PathResErrorKind::NotFound {
                parent: Some(PathRes::Ty(ty) | PathRes::TyAlias(_, ty, _)),
                ..
            } => !ty.has_invalid(db),
            PathResErrorKind::NotFound { .. }
            | PathResErrorKind::Ambiguous(_)
            | PathResErrorKind::Conflict(_)
            | PathResErrorKind::InvalidPathSegment(_)
            | PathResErrorKind::ArgNumMismatch { .. } => true,
            _ => false,
        }
    }

    pub fn method_selection(err: MethodSelectionError<'db>, path: PathId<'db>) -> Self {
        Self::new(PathResErrorKind::MethodSelection(err), path)
    }

    pub fn from_name_res_error(err: NameResolutionError<'db>, path: PathId<'db>) -> Self {
        let kind = match err {
            NameResolutionError::NotFound => PathResErrorKind::NotFound {
                parent: None,
                bucket: NameResBucket::default(),
            },
            NameResolutionError::Invalid => PathResErrorKind::ParseError,
            NameResolutionError::Ambiguous(vec) => PathResErrorKind::Ambiguous(vec),
            NameResolutionError::Conflict(_ident, vec) => PathResErrorKind::Conflict(vec),
            NameResolutionError::Invisible(_) => unreachable!(),
            NameResolutionError::InvalidPathSegment(_) => unreachable!(),
        };
        Self::new(kind, path)
    }

    pub fn print(&self) -> String {
        match &self.kind {
            PathResErrorKind::PendingDependency(_) | PathResErrorKind::PendingMember(_) => {
                "Pending dependency".to_string()
            }
            PathResErrorKind::NotFound { .. } => "Not found".to_string(),
            PathResErrorKind::ParseError => "Parse error".to_string(),
            PathResErrorKind::InvalidGenericArg => "Invalid generic argument".to_string(),
            PathResErrorKind::InvalidFamilyArg => "Invalid trait family argument".to_string(),
            PathResErrorKind::InvalidTraitArg { .. } => {
                "Trait argument failed compile-time evaluation".to_string()
            }
            PathResErrorKind::InvalidReceiverType(_) => {
                "Receiver type failed compile-time evaluation".to_string()
            }
            PathResErrorKind::Ambiguous(v) => format!("Ambiguous; {} options.", v.len()),
            PathResErrorKind::AmbiguousAssociatedType {
                name: _,
                candidates,
            } => {
                format!("Ambiguous associated type; {} options.", candidates.len())
            }
            PathResErrorKind::AmbiguousAssociatedConst {
                name: _,
                trait_insts,
            } => {
                format!(
                    "Ambiguous associated const; {} candidates.",
                    trait_insts.len()
                )
            }
            PathResErrorKind::InfiniteBoundRecursion { .. } => {
                "Infinite trait bound recursion".to_string()
            }
            PathResErrorKind::InvalidPathSegment(_) => "Invalid path segment".to_string(),
            PathResErrorKind::QualifiedTypeType(res) => match res.as_ref() {
                Ok(res) => format!(
                    "Expected type in qualified path, but found {}",
                    res.kind_name()
                ),
                Err(err) => err.print(),
            },
            PathResErrorKind::QualifiedTypeTrait(res) => match res.as_ref() {
                Ok(res) => format!(
                    "Expected trait qualifier in qualified path, but found {}",
                    res.kind_name()
                ),
                Err(err) => err.print(),
            },
            PathResErrorKind::Conflict(..) => "Conflicting definitions".to_string(),
            PathResErrorKind::ArgNumMismatch { expected, given } => {
                format!("Incorrect number of generic args; expected {expected}, given {given}.")
            }
            PathResErrorKind::ArgKindMisMatch { .. }
            | PathResErrorKind::AssocArgKindMismatch { .. } => {
                "Generic argument kind mismatch".to_string()
            }
            PathResErrorKind::ArgTypeMismatch { .. } => {
                "Generic const argument type mismatch".to_string()
            }
            PathResErrorKind::TraitGenericArgType { result, .. } => match result.as_ref() {
                Ok(_) => "Trait generic argument expects a type".to_string(),
                Err(err) => err.print(),
            },
            PathResErrorKind::MethodSelection(err) => match err {
                MethodSelectionError::AmbiguousInherentMethod(cands) => {
                    format!("Ambiguous method; {} inherent candidates.", cands.len())
                }
                MethodSelectionError::AmbiguousTraitMethod(ambiguous) => {
                    format!(
                        "Ambiguous method; {} trait candidates.",
                        ambiguous.diagnostic_traits.len()
                    )
                }
                MethodSelectionError::PendingDependency(reason) => reason.message().into(),
                MethodSelectionError::NotFound => "Method not found".to_string(),
                MethodSelectionError::InvisibleInherentMethod(_) => {
                    "Inherent method is not visible".to_string()
                }
                MethodSelectionError::InvisibleTraitMethod(traits) => {
                    format!("Trait is not in scope; {} candidate(s).", traits.len())
                }
                MethodSelectionError::ReceiverTypeMustBeKnown => {
                    "Receiver type must be known".to_string()
                }
            },
        }
    }

    fn is_infinite_bound_recursion(&self) -> bool {
        match &self.kind {
            PathResErrorKind::InfiniteBoundRecursion { .. } => true,
            PathResErrorKind::QualifiedTypeType(result)
            | PathResErrorKind::QualifiedTypeTrait(result)
            | PathResErrorKind::TraitGenericArgType { result, .. } => {
                matches!(result.as_ref(), Err(inner) if inner.is_infinite_bound_recursion())
            }
            _ => false,
        }
    }

    /// The diagnostic for an error in a path written where `expected` is. A
    /// fault in a trait argument, which a path resolution diagnostic cannot
    /// describe, is reported as that fault at the trait path.
    pub fn into_diag(
        self,
        db: &'db dyn HirAnalysisDb,
        path: PathId<'db>,
        path_span: LazyPathSpan<'db>,
        expected: ExpectedPathKind,
    ) -> Option<TyDiagCollection<'db>> {
        let kind = self.kind;
        let failed_idx = self.failed_at.segment_index(db);
        let seg_span = path_span.clone().segment(failed_idx);
        let seg_path = path.segment(db, failed_idx).unwrap_or(self.failed_at);

        let (span, ident) = if matches!(
            seg_path.kind(db),
            PathKind::QualifiedType { .. } | PathKind::Type(_)
        ) {
            (seg_span.clone().into_atom().into(), IdentId::new(db, "")) // ident is unused in this case
        } else {
            (
                seg_span.clone().ident().into(),
                seg_path.ident(db).to_opt()?,
            )
        };

        let diag = match kind {
            PathResErrorKind::PendingDependency(_) | PathResErrorKind::PendingMember(_) => {
                return None;
            }
            PathResErrorKind::ParseError
            | PathResErrorKind::InvalidGenericArg
            | PathResErrorKind::InvalidFamilyArg => return None,
            PathResErrorKind::InvalidReceiverType(ty) => {
                return emit_invalid_ty_error(db, ty, seg_span.into_atom().into());
            }
            PathResErrorKind::InvalidTraitArg {
                arg,
                applied_default,
            } => {
                let fault = emit_invalid_ty_error(db, arg, path_span.clone().into())?;
                return Some(if applied_default {
                    TyLowerDiag::RevealedConstFault {
                        site: path_span.into(),
                        revealed_by: RevealedBy::AppliedDefault,
                        fault: Box::new(fault),
                    }
                    .into()
                } else {
                    fault
                });
            }
            // `G<W>::mk`: the written arguments made the parent type invalid, so
            // the error is theirs, not the missing name's.
            PathResErrorKind::NotFound {
                parent: Some(PathRes::Ty(ty) | PathRes::TyAlias(_, ty, _)),
                ..
            } if let Some(parent) = self.failed_at.parent(db)
                && parent.generic_args(db).is_given(db)
                && let Some(diag) = emit_invalid_ty_error(
                    db,
                    ty,
                    path_span
                        .clone()
                        .segment(parent.segment_index(db))
                        .generic_args()
                        .into(),
                ) =>
            {
                return Some(diag);
            }
            PathResErrorKind::NotFound { parent, bucket } => {
                if let Some(nr) = bucket.iter_ok().next() {
                    if path != self.failed_at {
                        PathResDiag::InvalidPathSegment {
                            span,
                            segment: self.failed_at,
                            defined_at: nr.kind.name_span(db),
                        }
                    } else {
                        match expected {
                            ExpectedPathKind::Record | ExpectedPathKind::Type => {
                                PathResDiag::ExpectedType(span, ident, nr.kind_name())
                            }
                            ExpectedPathKind::Trait => {
                                PathResDiag::ExpectedTrait(span, ident, nr.kind_name())
                            }
                            ExpectedPathKind::Value => {
                                PathResDiag::ExpectedValue(span, ident, nr.kind_name())
                            }
                            ExpectedPathKind::Function => {
                                func_not_found_err(db, span, ident, parent)
                            }
                            _ => PathResDiag::NotFound(span, ident),
                        }
                    }
                } else if expected == ExpectedPathKind::Function {
                    func_not_found_err(db, span, ident, parent)
                } else {
                    PathResDiag::NotFound(span, ident)
                }
            }

            PathResErrorKind::Ambiguous(cands) => PathResDiag::ambiguous(db, span, ident, cands),

            PathResErrorKind::ArgNumMismatch { expected, given } => PathResDiag::ArgNumMismatch {
                span,
                ident,
                expected,
                given,
            },

            PathResErrorKind::ArgKindMisMatch { expected, given }
            | PathResErrorKind::AssocArgKindMismatch { expected, given } => {
                PathResDiag::ArgKindMismatch {
                    span,
                    ident,
                    expected,
                    given,
                }
            }

            PathResErrorKind::ArgTypeMismatch { expected, given } => PathResDiag::ArgTypeMismatch {
                span,
                ident,
                expected,
                given,
            },

            PathResErrorKind::InvalidPathSegment(res) => PathResDiag::InvalidPathSegment {
                span,
                segment: seg_path,
                defined_at: res.name_span(db),
            },

            PathResErrorKind::Conflict(spans) => PathResDiag::Conflict(ident, spans),

            PathResErrorKind::AmbiguousAssociatedType { name, candidates } => {
                PathResDiag::AmbiguousAssociatedType {
                    span,
                    name,
                    candidates,
                }
            }

            PathResErrorKind::AmbiguousAssociatedConst { name, trait_insts } => {
                PathResDiag::AmbiguousAssociatedConst {
                    primary: span,
                    name,
                    trait_insts,
                }
            }

            PathResErrorKind::InfiniteBoundRecursion { context } => {
                PathResDiag::InfiniteBoundRecursion(
                    span,
                    format!("cyclic trait reference prevented lowering this {context}"),
                )
            }

            PathResErrorKind::QualifiedTypeType(result) => {
                let ty_span = seg_span.qualified_type().ty().into_path_type().path();
                match *result {
                    Ok(res) => {
                        let type_ident = if let PathKind::QualifiedType { type_, .. } =
                            seg_path.kind(db)
                            && let TypeKind::Path(type_path) = type_.data(db)
                        {
                            type_path.unwrap().ident(db).unwrap()
                        } else {
                            ident
                        };
                        PathResDiag::ExpectedType(ty_span.into(), type_ident, res.kind_name())
                    }
                    Err(inner) => {
                        let failed = inner.failed_at;
                        return inner.into_diag(db, failed, ty_span, ExpectedPathKind::Type);
                    }
                }
            }
            PathResErrorKind::QualifiedTypeTrait(result) => {
                let trait_span = seg_span.qualified_type().trait_qualifier();
                match *result {
                    Ok(res) => {
                        let trait_ident = match seg_path.kind(db) {
                            PathKind::QualifiedType { trait_, .. } => {
                                trait_.path(db).unwrap().ident(db).unwrap()
                            }
                            PathKind::Ident { .. }
                            | PathKind::BoundItem { .. }
                            | PathKind::Type(_) => ident,
                        };
                        let span = trait_span.name().into();
                        PathResDiag::ExpectedTrait(span, trait_ident, res.kind_name())
                    }
                    Err(inner) => {
                        let failed = inner.failed_at;
                        let span = trait_span.path();
                        return inner.into_diag(db, failed, span, ExpectedPathKind::Trait);
                    }
                }
            }

            PathResErrorKind::MethodSelection(err) => match err {
                MethodSelectionError::ReceiverTypeMustBeKnown => PathResDiag::TypeMustBeKnown(span),
                MethodSelectionError::AmbiguousInherentMethod(candidates) => {
                    PathResDiag::AmbiguousInherentMethod {
                        primary: span,
                        method_name: ident,
                        candidates,
                    }
                }
                MethodSelectionError::AmbiguousTraitMethod(ambiguous) => {
                    PathResDiag::AmbiguousTrait {
                        primary: span,
                        method_name: ident,
                        trait_insts: ambiguous.diagnostic_traits,
                    }
                }
                MethodSelectionError::InvisibleInherentMethod(func) => {
                    PathResDiag::Invisible(span, Some(ident), func.name_span().into())
                }
                MethodSelectionError::InvisibleTraitMethod(traits) => {
                    PathResDiag::InvisibleAmbiguousTrait {
                        primary: span,
                        traits,
                    }
                }
                MethodSelectionError::PendingDependency(_) => return None,
                MethodSelectionError::NotFound => PathResDiag::NotFound(span, ident),
            },

            // The path's own diagnostic, where the argument writes it.
            PathResErrorKind::TraitGenericArgType {
                arg_idx,
                nth,
                into_families,
                result,
            } => {
                let arg = path_span
                    .clone()
                    .segment(failed_idx)
                    .generic_args()
                    .arg(arg_idx);
                let (ty, ty_span, position) =
                    match seg_path.generic_args(db).data(db).get(arg_idx)? {
                        GenericArg::Type(ty_arg) => (
                            ty_arg.ty,
                            arg.into_type_arg().ty(),
                            TypePosition::GenericArg,
                        ),
                        GenericArg::AssocType(binding) => (
                            binding.ty,
                            arg.into_assoc_type_arg().ty(),
                            TypePosition::Type,
                        ),
                        GenericArg::Const(_)
                        | GenericArg::Mode(_)
                        | GenericArg::Infer
                        | GenericArg::Kind(_) => {
                            return None;
                        }
                    };
                let mut visited = 0;
                let (arg_path, span) = find_written_path(
                    db,
                    ty.to_opt()?,
                    position,
                    Some(ty_span),
                    &mut WrittenPathWalk::new(into_families),
                    &mut |arg_path, _, span| {
                        visited += 1;
                        (visited > nth).then_some((arg_path, span))
                    },
                )?;
                let span = span?;
                match *result {
                    Ok(res) => PathResDiag::ExpectedType(
                        span.into(),
                        arg_path.ident(db).to_opt()?,
                        res.kind_name(),
                    ),
                    Err(inner) => {
                        return inner.into_diag(db, arg_path, span, ExpectedPathKind::Type);
                    }
                }
            }
        };
        Some(diag.into())
    }
}

fn func_not_found_err<'db>(
    db: &'db dyn HirAnalysisDb,
    span: DynLazySpan<'db>,
    ident: IdentId<'db>,
    parent: Option<PathRes<'db>>,
) -> PathResDiag<'db> {
    match parent {
        Some(PathRes::Ty(ty) | PathRes::TyAlias(_, ty, _)) if !ty.has_invalid(db) => {
            PathResDiag::MethodNotFound {
                primary: span,
                method_name: ident,
                receiver: Either::Left(ty),
            }
        }
        Some(PathRes::Trait(t)) => PathResDiag::MethodNotFound {
            primary: span,
            method_name: ident,
            receiver: Either::Right(t),
        },
        _ => PathResDiag::NotFound(span, ident),
    }
}

/// Panics if `path` has more than one segment.
pub fn resolve_ident_to_bucket<'db>(
    db: &'db dyn HirAnalysisDb,
    path: PathId<'db>,
    scope: ScopeId<'db>,
) -> &'db NameResBucket<'db> {
    assert!(path.parent(db).is_none());
    resolve_query(db, make_query(db, path, scope))
}

/// Resolves only the definition named by a type-domain path, without lowering
/// any generic arguments attached to its segments.
///
/// Raw trait-impl collection uses this to build candidate indexes before the
/// trait environment exists. Full path resolution is intentionally unsuitable
/// there because const generic expressions can type-check operators through
/// that same environment.
/// Returns the nearest enclosing module scope (`Mod` or `TopMod`) of `scope`
/// if `scope` lies inside a generated `mod name with (Provider)`.
pub(crate) fn enclosing_generated_item_mod_scope<'db>(
    db: &'db dyn HirAnalysisDb,
    scope: ScopeId<'db>,
) -> Option<ScopeId<'db>> {
    let mut nearest_mod = None;
    let mut cur = Some(scope);
    while let Some(s) = cur {
        if nearest_mod.is_none()
            && matches!(s, ScopeId::Item(ItemKind::Mod(_) | ItemKind::TopMod(_)))
        {
            nearest_mod = Some(s);
        }
        if let ScopeId::Item(ItemKind::Mod(m)) = s
            && m.generate_request_key(db).is_some()
        {
            return nearest_mod;
        }
        cur = s.parent(db);
    }
    None
}

/// Returns the nearest lexically enclosing item scope in `scope` belonging to
/// `frame_id` that declares a generic parameter named `ident` (type parameter,
/// or const parameter when `accept_value` is `true`).
pub(crate) fn enclosing_quote_frame_generic_param_scope<'db>(
    db: &'db dyn HirAnalysisDb,
    scope: ScopeId<'db>,
    ident: IdentId<'db>,
    frame_id: usize,
    accept_value: bool,
) -> Option<ScopeId<'db>> {
    use crate::hir_def::{GenericParam, GenericParamOwner};
    let mut cur = Some(scope);
    while let Some(s) = cur {
        if let ScopeId::Item(item) = s
            // Interface and implementation quotations share one method binder.
            && (s.data(db).quote_frame_id == Some(frame_id)
                || matches!(item, ItemKind::Func(f) if f.interface_quote_frame(db) == Some(frame_id)))
            && let Some(owner) = GenericParamOwner::from_item_opt(item)
        {
            for view in owner.params(db) {
                let matches_domain = match view.param {
                    GenericParam::Type(_) => true,
                    GenericParam::Const(_) => accept_value,
                };
                if matches_domain && view.param.name().to_opt() == Some(ident) {
                    return Some(s);
                }
            }
        }
        if matches!(s, ScopeId::Item(ItemKind::Mod(_) | ItemKind::TopMod(_))) {
            break;
        }
        cur = s.parent(db);
    }
    None
}

/// Returns the nearest enclosing generated root module scope (`mod name with (...)`)
/// containing `scope` (including `scope` itself if it is one).
pub(crate) fn nearest_generated_root_mod<'db>(
    db: &'db dyn HirAnalysisDb,
    scope: ScopeId<'db>,
) -> Option<ScopeId<'db>> {
    let mut cur = Some(scope);
    while let Some(s) = cur {
        if let ScopeId::Item(ItemKind::Mod(m)) = s
            && m.generate_request_key(db).is_some()
        {
            return Some(s);
        }
        cur = s.parent(db);
    }
    None
}

/// Returns `true` if `candidate` is an enclosing module scope at or inside the
/// nearest generated root module containing `current`.
pub(crate) fn is_enclosing_generated_mod_scope<'db>(
    db: &'db dyn HirAnalysisDb,
    candidate: ScopeId<'db>,
    current: ScopeId<'db>,
) -> bool {
    if !matches!(candidate, ScopeId::Item(ItemKind::Mod(_))) {
        return false;
    }
    let mut seen_candidate = false;
    let mut cur = Some(current);
    while let Some(s) = cur {
        if s == candidate {
            seen_candidate = true;
        }
        if let ScopeId::Item(ItemKind::Mod(m)) = s
            && m.generate_request_key(db).is_some()
        {
            return seen_candidate;
        }
        cur = s.parent(db);
    }
    false
}

/// Returns `true` if a quoted path segment resolved inside a module belonging to
/// the current generated root module must be blocked, either because it hits a
/// sibling quotation fragment or because a `super` step escapes the generated
/// root module into the consumer's enclosing module.
fn is_blocked_quoted_mod_member<'db>(
    db: &'db dyn HirAnalysisDb,
    segment: PathId<'db>,
    res: &NameRes<'db>,
    origin: crate::hir_def::QuotedPathOrigin<'db>,
    gen_root: ScopeId<'db>,
) -> bool {
    if binding_scope(res)
        .and_then(|s| s.data(db).quote_frame_id)
        .is_some_and(|fid| fid != origin.frame_id)
    {
        return true;
    }
    if segment.ident(db).to_opt().is_some_and(|id| id.is_super(db))
        && res
            .scope()
            .is_some_and(|s| nearest_generated_root_mod(db, s) != Some(gen_root))
    {
        return true;
    }
    false
}

/// Returns `true` if `res` refers to a generated item belonging to the same
/// quotation fragment (`frame_id`).
pub(crate) fn name_res_matches_quote_frame<'db>(
    db: &'db dyn HirAnalysisDb,
    res: &NameRes<'db>,
    frame_id: usize,
) -> bool {
    binding_scope(res).is_some_and(|s| s.data(db).quote_frame_id == Some(frame_id))
}

/// Filter before choosing a domain or diagnosing ambiguity. An import
/// belongs to the frame of the use statement, not its target.
pub(crate) fn block_names_in_frame<'db>(
    db: &'db dyn HirAnalysisDb,
    bucket: &NameResBucket<'db>,
    frame: usize,
) -> NameResBucket<'db> {
    let visible = |res: &NameRes<'db>| {
        binding_scope(res)
            .and_then(|s| s.data(db).quote_frame_id)
            .is_none_or(|id| id == frame)
    };
    let mut filtered = bucket.clone();
    for (_, result) in &mut filtered.bucket {
        match result {
            Ok(res) if !visible(res) => *result = Err(NameResolutionError::NotFound),
            Err(NameResolutionError::Ambiguous(candidates)) => {
                candidates.retain(visible);
                match candidates.as_slice() {
                    [] => *result = Err(NameResolutionError::NotFound),
                    [only] => *result = Ok(only.clone()),
                    _ => {}
                }
            }
            _ => {}
        }
    }
    filtered
}

fn binding_scope<'db>(res: &NameRes<'db>) -> Option<ScopeId<'db>> {
    use super::name_resolver::NameDerivation;
    // An import introduces a binding in its own fragment, even when the
    // imported declaration comes from an authored module.
    match res.derivation.origin() {
        NameDerivation::NamedImported(use_) | NameDerivation::GlobImported(use_) => {
            Some(ScopeId::from_item((*use_).into()))
        }
        _ => res.scope(),
    }
}

fn quote_head_matches_generated_mod<'db>(
    db: &'db dyn HirAnalysisDb,
    ident: IdentId<'db>,
    res: &NameRes<'db>,
    frame_id: usize,
    current_scope: ScopeId<'db>,
) -> bool {
    if name_res_matches_quote_frame(db, res, frame_id) {
        return true;
    }
    let name = ident.data(db);
    (name == "super" || name == "self")
        && res
            .scope()
            .is_some_and(|s| is_enclosing_generated_mod_scope(db, s, current_scope))
}

pub(crate) fn resolve_type_path_definition<'db>(
    db: &'db dyn HirAnalysisDb,
    path: PathId<'db>,
    scope: ScopeId<'db>,
) -> Option<NameResKind<'db>> {
    early_type_definition(db, path, scope, false).ok().flatten()
}

/// The import graph itself needs raw definitions to classify imports.
/// The trait index also needs to distinguish pending paths from absent ones.
pub(crate) fn early_type_definition<'db>(
    db: &'db dyn HirAnalysisDb,
    path: PathId<'db>,
    scope: ScopeId<'db>,
    check_imports: bool,
) -> Result<Option<NameResKind<'db>>, PathResErrorKind<'db>> {
    let mut parent_scope = None;
    for segment_idx in 0..path.len(db) {
        let Some(segment) = path.segment(db, segment_idx) else {
            return Ok(None);
        };
        if let PathKind::BoundItem { item, .. } = segment.kind(db) {
            let target_scope = match item {
                crate::hir_def::BoundTarget::Authored(scope) => scope.resolve(db),
                crate::hir_def::BoundTarget::Primitive(prim) => {
                    return Ok((segment_idx + 1 == path.len(db)).then_some(NameResKind::Prim(prim)));
                }
            };
            if segment_idx + 1 == path.len(db) {
                return Ok(Some(NameResKind::Scope(target_scope)));
            }
            parent_scope = Some(target_scope);
            continue;
        }
        if !matches!(segment.kind(db), PathKind::Ident { .. }) {
            return Ok(None);
        }
        let query_scope = parent_scope.unwrap_or_else(|| {
            if !segment.is_self_ty(db)
                && let Some(origin) = segment.local_quote_origin(db)
            {
                if let Some(ident) = segment.ident(db).to_opt()
                    && let Some(param_scope) = enclosing_quote_frame_generic_param_scope(
                        db,
                        scope,
                        ident,
                        origin.frame_id,
                        false,
                    )
                {
                    return param_scope;
                }
                if let Some(gen_mod_scope) = enclosing_generated_item_mod_scope(db, scope)
                    && let Some(ident) = segment.ident(db).to_opt()
                {
                    let local_dir = QueryDirective::for_scope(db, gen_mod_scope).disallow_lex();
                    let local_q = EarlyNameQueryId::new(db, ident, gen_mod_scope, local_dir);
                    if let Ok(res) = resolve_query(db, local_q).pick(NameDomain::TYPE)
                        && quote_head_matches_generated_mod(db, ident, res, origin.frame_id, scope)
                    {
                        return gen_mod_scope;
                    }
                }
                origin.producer.resolve(db)
            } else {
                scope
            }
        });
        let query = make_query(db, segment, query_scope);
        let bucket = if check_imports {
            crate::core::meta_pending::lookup(db, query, NameDomain::TYPE)
                .map_err(PathResErrorKind::PendingDependency)?
        } else {
            resolve_query(db, query)
        };
        let Ok(resolved) = bucket.pick(NameDomain::TYPE) else {
            return Ok(None);
        };
        if let Some(p_scope) = parent_scope
            && matches!(p_scope, ScopeId::Item(ItemKind::Mod(_)))
            && let Some(origin) = segment.root_quote_origin(db)
            && let Some(gen_root) = nearest_generated_root_mod(db, scope)
            && nearest_generated_root_mod(db, p_scope) == Some(gen_root)
            && is_blocked_quoted_mod_member(db, segment, resolved, origin, gen_root)
        {
            return Ok(None);
        }
        if segment_idx + 1 == path.len(db) {
            return Ok(Some(resolved.kind));
        }
        parent_scope = resolved.scope();
    }
    Ok(None)
}

/// Makes the query for the last segment of `path` in `scope`. Only a path's
/// first segment is looked up in lexical parents and external ingots.
fn make_query<'db>(
    db: &'db dyn HirAnalysisDb,
    path: PathId<'db>,
    scope: ScopeId<'db>,
) -> EarlyNameQueryId<'db> {
    let directive = if path.segment_index(db) == 0 {
        QueryDirective::new()
    } else {
        QueryDirective::new().disallow_external().disallow_lex()
    };

    let name = path
        .ident(db)
        .to_opt()
        .unwrap_or_else(|| IdentId::new(db, "_".to_string()));
    EarlyNameQueryId::new(db, name, scope, directive)
}

#[derive(Debug, Clone, PartialEq, Eq, Hash, salsa::SalsaValue)]
pub enum PathRes<'db> {
    Ty(TyId<'db>),
    /// A type alias, with its expansion and the arguments of all its
    /// parameters (`TyAlias::instantiate`), unless it is unbound. Its
    /// parameters' bounds are an obligation of the arguments, which the
    /// expansion does not hold (`PathRequirements`).
    TyAlias(TyAlias<'db>, TyId<'db>, Option<Vec<TyId<'db>>>),
    Func(TyId<'db>),
    FuncParam(ItemKind<'db>, u16),
    Trait(TraitInstId<'db>),
    /// A trait-associated function resolved via a trait path, e.g. `T::make`.
    ///
    /// Carries the trait reference as written (including generic args and assoc-type bindings),
    /// with `Self` still bound to the trait's `Self` type parameter. The type checker is
    /// responsible for instantiating `Self` to an inference variable and later confirming that
    /// an impl exists.
    TraitMethod(TraitInstId<'db>, Func<'db>),
    EnumVariant(ResolvedVariant<'db>),
    Const(Const<'db>, TyId<'db>),
    Mod(ScopeId<'db>),
    Method(TyId<'db>, MethodCandidate<'db>),
    TraitConst(TyId<'db>, TraitInstId<'db>, IdentId<'db>),
    /// An associated const defined in an inherent `impl` block,
    /// e.g. `Foo::SIZE` where `impl Foo { const SIZE: u256 = 32 }`.
    InherentConst(TyId<'db>, Impl<'db>, IdentId<'db>),
}

impl<'db> PathRes<'db> {
    pub fn map_over_ty<F>(self, mut f: F) -> Self
    where
        F: FnMut(TyId<'db>) -> TyId<'db>,
    {
        match self {
            PathRes::Ty(ty) => PathRes::Ty(f(ty)),
            PathRes::TyAlias(alias, ty, args) => PathRes::TyAlias(alias, f(ty), args),
            PathRes::Func(ty) => PathRes::Func(f(ty)),
            PathRes::Const(const_, ty) => PathRes::Const(const_, f(ty)),
            PathRes::EnumVariant(v) => PathRes::EnumVariant(ResolvedVariant { ty: f(v.ty), ..v }),
            // TODO: map over candidate ty?
            PathRes::Method(ty, candidate) => PathRes::Method(f(ty), candidate),
            PathRes::TraitConst(ty, inst, name) => PathRes::TraitConst(f(ty), inst, name),
            PathRes::InherentConst(ty, impl_, name) => PathRes::InherentConst(f(ty), impl_, name),
            r @ (PathRes::Trait(_)
            | PathRes::TraitMethod(..)
            | PathRes::Mod(_)
            | PathRes::FuncParam(..)) => r,
        }
    }

    /// Records types that can be lost when an alias expands or path lookup
    /// proceeds through a receiver. Templates also keep parameter-dependent
    /// operands so their later substitution can reveal a family.
    pub(crate) fn add_formed_types(
        &self,
        db: &'db dyn HirAnalysisDb,
        path: PathId<'db>,
        flags: TyFlags,
        is_receiver: impl FnOnce() -> bool,
        found: &mut Vec<TyId<'db>>,
    ) {
        let mut add = |ty: TyId<'db>| {
            if ty.flags(db).intersects(flags) {
                found.push(ty);
            }
        };
        if let PathRes::TyAlias(alias, _, Some(args)) = self {
            args.iter().copied().for_each(&mut add);
            alias
                .instantiated_formed_types(db, args)
                .into_iter()
                .for_each(&mut add);
        }
        if let PathRes::Ty(ty) | PathRes::TyAlias(_, ty, _) = self
            && ty.flags(db).intersects(flags)
            && is_receiver()
        {
            if let TyData::QualifiedTy(inst) = ty.data(db) {
                if let PathKind::QualifiedType { trait_, .. } = path.kind(db) {
                    let explicit = explicit_trait_ref_arg_count(db, trait_);
                    inst.args(db)
                        .iter()
                        .copied()
                        .take(explicit + 1)
                        .for_each(&mut add);
                    visit_trait_default_types(db, *inst, explicit, &mut add);
                } else {
                    inst.args(db).iter().copied().for_each(&mut add);
                }
                inst.assoc_type_bindings(db).values().copied().for_each(add);
            } else {
                add(*ty);
            }
        }
    }

    pub fn as_scope(&self, db: &'db dyn HirAnalysisDb) -> Option<ScopeId<'db>> {
        match self {
            PathRes::Ty(ty) | PathRes::Func(ty) => ty.as_scope(db),
            PathRes::Const(const_, _) => Some(const_.scope()),
            PathRes::TraitConst(_ty, inst, name) => {
                let trait_ = inst.def(db);
                let idx = trait_.const_index(db, *name)? as u16;
                Some(ScopeId::TraitConst(trait_, idx))
            }
            PathRes::InherentConst(_ty, impl_, name) => {
                let idx = impl_.const_index(db, *name)? as u16;
                Some(ScopeId::ImplConst(*impl_, idx))
            }
            PathRes::TyAlias(alias, ..) => Some(alias.alias.scope()),
            PathRes::Trait(trait_) => Some(trait_.def(db).scope()),
            PathRes::TraitMethod(_inst, method) => Some(method.scope()),
            PathRes::EnumVariant(variant) => Some(ScopeId::Variant(variant.variant)),
            PathRes::FuncParam(item, idx) => Some(ScopeId::FuncParam(*item, *idx)),
            PathRes::Mod(scope) => Some(*scope),
            PathRes::Method(_, cand) => {
                let scope = match cand {
                    MethodCandidate::InherentMethod(cand) => cand.def.scope(),
                    MethodCandidate::TraitMethod(c) | MethodCandidate::NeedsConfirmation(c) => {
                        c.method.scope()
                    }
                };
                Some(scope)
            }
        }
    }

    pub fn is_visible_from(&self, db: &'db dyn HirAnalysisDb, from_scope: ScopeId<'db>) -> bool {
        match self {
            PathRes::Ty(ty) | PathRes::Func(ty) => is_ty_visible_from(db, *ty, from_scope),
            PathRes::Const(const_, _) => is_scope_visible_from(db, const_.scope(), from_scope),
            PathRes::TraitConst(_, inst, _) => {
                // Associated consts behave like trait methods: the trait does not
                // need to be imported as long as it's otherwise visible.
                is_scope_visible_from(db, inst.def(db).scope(), from_scope)
            }
            // Anything else is as visible as its own scope, which for a method is
            // its definition, not its receiver type or trait. An inherent const
            // whose impl no longer has the name has no scope and isn't visible.
            r => r
                .as_scope(db)
                .is_some_and(|scope| is_scope_visible_from(db, scope, from_scope)),
        }
    }

    pub fn name_span(&self, db: &'db dyn HirAnalysisDb) -> Option<DynLazySpan<'db>> {
        self.as_scope(db)?.name_span(db)
    }

    pub fn pretty_path(&self, db: &'db dyn HirAnalysisDb) -> Option<String> {
        let ty_path = |ty: TyId<'db>| {
            if let Some(scope) = ty.as_scope(db) {
                scope.pretty_path(db)
            } else {
                Some(ty.pretty_print(db).to_string())
            }
        };

        match self {
            PathRes::Ty(ty) | PathRes::Func(ty) => ty_path(*ty),
            PathRes::EnumVariant(v) => Some(format!(
                "{}::{}",
                ty_path(v.ty).unwrap_or_else(|| "<missing>".into()),
                v.variant.name(db)?
            )),
            PathRes::TraitConst(ty, _, name) | PathRes::InherentConst(ty, _, name) => {
                Some(format!(
                    "{}::{}",
                    ty_path(*ty).unwrap_or_else(|| "<missing>".into()),
                    name.data(db)
                ))
            }
            PathRes::TyAlias(..)
            | PathRes::Const(..)
            | PathRes::TraitMethod(..)
            | PathRes::Trait(..)
            | PathRes::Mod(..)
            | PathRes::FuncParam(..) => self.as_scope(db)?.pretty_path(db),

            PathRes::Method(ty, cand) => Some(format!(
                "{}::{}",
                ty_path(*ty).unwrap_or_else(|| "<missing>".into()),
                cand.name(db).data(db)
            )),
        }
    }

    pub fn kind_name(&self) -> &'static str {
        match self {
            PathRes::Ty(_) => "type",
            PathRes::TyAlias(..) => "type alias",
            PathRes::Func(_) => "function",
            PathRes::FuncParam(..) => "function parameter",
            PathRes::Trait(_) => "trait",
            PathRes::TraitMethod(..) => "trait method",
            PathRes::EnumVariant(_) => "enum variant",
            PathRes::Const(..) => "constant",
            PathRes::TraitConst(..) => "constant",
            PathRes::InherentConst(..) => "constant",
            PathRes::Mod(_) => "module",
            PathRes::Method(..) => "method",
        }
    }
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash, salsa::SalsaValue)]
pub struct ResolvedVariant<'db> {
    pub ty: TyId<'db>,
    pub variant: EnumVariant<'db>,
    pub path: PathId<'db>,
}

impl<'db> ResolvedVariant<'db> {
    pub fn enum_(&self, db: &'db dyn HirAnalysisDb) -> Enum<'db> {
        self.ty.as_enum(db).unwrap()
    }

    pub fn kind(&self, db: &'db dyn HirAnalysisDb) -> VariantKind<'db> {
        self.variant.kind(db)
    }

    pub fn iter_field_types(
        &self,
        db: &'db dyn HirAnalysisDb,
    ) -> impl Iterator<Item = Binder<'db, TyId<'db>>> {
        self.ty
            .adt_def(db)
            .unwrap()
            .fields(db)
            .get(self.variant.idx as usize)
            .unwrap()
            .iter_types(db)
    }

    pub fn constructor_func_ty(&self, db: &'db dyn HirAnalysisDb) -> Option<TyId<'db>> {
        let mut ty = TyId::func(db, self.to_callable(db)?);

        for &arg in self.ty.generic_args(db) {
            if ty.applicable_ty(db).is_some() {
                ty = TyId::app(db, ty, arg);
            }
        }
        Some(ty)
    }

    pub fn to_callable(&self, db: &'db dyn HirAnalysisDb) -> Option<CallableDef<'db>> {
        if !matches!(self.variant.kind(db), VariantKind::Tuple(_)) {
            return None;
        }

        Some(CallableDef::VariantCtor(self.variant))
    }
}

pub fn resolve_path<'db>(
    db: &'db dyn HirAnalysisDb,
    path: PathId<'db>,
    scope: ScopeId<'db>,
    assumptions: PredicateListId<'db>,
    resolve_tail_as_value: bool,
) -> PathResolutionResult<'db, PathRes<'db>> {
    let lowering_cx = LoweringContext::new();
    resolve_path_with_minter(
        db,
        path,
        scope,
        assumptions,
        resolve_tail_as_value,
        &lowering_cx,
    )
}

/// Like [`resolve_path`], but resolves with the caller's lowering context, so
/// const bodies follow its mode. Each resolved segment is also reported to
/// the context, which keeps it when its lowering records resolutions.
pub(crate) fn resolve_path_with_minter<'db>(
    db: &'db dyn HirAnalysisDb,
    path: PathId<'db>,
    scope: ScopeId<'db>,
    assumptions: PredicateListId<'db>,
    resolve_tail_as_value: bool,
    lowering_cx: &LoweringContext<'db>,
) -> PathResolutionResult<'db, PathRes<'db>> {
    resolve_path_impl(
        db,
        path,
        scope,
        assumptions,
        resolve_tail_as_value,
        true,
        false,
        None,
        &mut |path, res: &mut PathRes<'db>, _| {
            lowering_cx.record_resolution(path, res);
            lowering_cx.record_const_resolution(db, res);
        },
        lowering_cx,
    )
}

/// Returns `(path, defined_at)` if the resolved path segment `reso` is not
/// visible from `from_scope`.
///
/// - `Self` names the enclosing header target, whose visibility is checked at
///   the header declaration.
/// - For a concrete associated-type segment, the denoted-type visibility check
///   is skipped when the declaring trait can be named by a plain path from
///   `from_scope` (`assoc_trait_nameable == true`).
pub(crate) fn segment_visibility_error<'db>(
    db: &'db dyn HirAnalysisDb,
    path: PathId<'db>,
    reso: &PathRes<'db>,
    assoc_trait_nameable: bool,
    from_scope: ScopeId<'db>,
) -> Option<(PathId<'db>, Option<DynLazySpan<'db>>)> {
    if path.is_self_ty(db)
        || assoc_trait_nameable
        || matches!(path.kind(db), PathKind::BoundItem { .. })
    {
        return None;
    }
    let effective_from = match path.root_quote_origin(db) {
        Some(origin)
            if reso.as_scope(db).is_some_and(|s| {
                s.data(db).quote_frame_id == Some(origin.frame_id)
                    || s.parent(db)
                        .is_some_and(|p| p.data(db).quote_frame_id == Some(origin.frame_id))
            }) =>
        {
            from_scope
        }
        Some(origin) => origin.producer.resolve(db),
        None => from_scope,
    };
    (!reso.is_visible_from(db, effective_from)).then(|| (path, reso.name_span(db)))
}

/// Like [`resolve_path_with_minter`], and `observer` sees each segment's
/// resolution, in order, before the next segment is resolved from it. It may
/// replace the resolution, which the lowering context records as resolved.
/// `assoc_trait_nameable` is `true` when the segment resolved to a concrete
/// associated type through a declaring trait that can be named by a plain path
/// from `scope`.
pub(crate) fn resolve_path_with_observer_and_minter<'db, F>(
    db: &'db dyn HirAnalysisDb,
    path: PathId<'db>,
    scope: ScopeId<'db>,
    assumptions: PredicateListId<'db>,
    resolve_tail_as_value: bool,
    observer: &mut F,
    lowering_cx: &LoweringContext<'db>,
) -> PathResolutionResult<'db, PathRes<'db>>
where
    F: FnMut(PathId<'db>, &mut PathRes<'db>, bool),
{
    resolve_path_impl(
        db,
        path,
        scope,
        assumptions,
        resolve_tail_as_value,
        true,
        true,
        None,
        &mut |path, res: &mut PathRes<'db>, assoc_trait_nameable| {
            observer(path, res, assoc_trait_nameable);
            lowering_cx.record_resolution(path, res);
            lowering_cx.record_const_resolution(db, res);
        },
        lowering_cx,
    )
}

/// The trait that the bare ident `path`, written where a trait is expected in
/// `scope`, names although it resolves to `definition`, an associated type of
/// an enclosing trait that lexically shadows a same-named trait
/// (`trait Abi { type Decoder: Decoder<Self> }`). It is looked up from outside
/// the shadowing trait.
pub(crate) fn shadowed_trait<'db>(
    db: &'db dyn HirAnalysisDb,
    path: PathId<'db>,
    scope: ScopeId<'db>,
    definition: NameResKind<'db>,
) -> Option<&'db NameRes<'db>> {
    if let NameResKind::Scope(ScopeId::TraitType(shadowing_trait, _)) = definition
        && path.parent(db).is_none()
        // The shadow can only come from a trait that encloses the use site.
        && scope.is_transitive_child_of(db, shadowing_trait.scope())
        && let Some(outer_scope) = shadowing_trait.scope().parent(db)
        && let Ok(outer) = resolve_ident_to_bucket(db, path, outer_scope).pick(NameDomain::TYPE)
        && matches!(outer.kind, NameResKind::Scope(ScopeId::Item(ItemKind::Trait(_))))
    {
        Some(outer)
    } else {
        None
    }
}

/// Resolves the trait declaration named by `path` in `scope`, including when
/// a bare name is lexically shadowed by an enclosing trait's associated type.
pub(crate) fn resolve_trait_path_definition<'db>(
    db: &'db dyn HirAnalysisDb,
    path: PathId<'db>,
    scope: ScopeId<'db>,
) -> Option<Trait<'db>> {
    let definition = resolve_type_path_definition(db, path, scope)?;
    let kind = shadowed_trait(db, path, scope, definition).map_or(definition, |outer| outer.kind);
    match kind {
        NameResKind::Scope(ScopeId::Item(ItemKind::Trait(trait_))) => Some(trait_),
        _ => None,
    }
}

/// Outcome of resolving a trait-position path up to its final segment before
/// lowering that final segment's generic arguments.
enum TraitPathHead<'db> {
    /// All non-final segments resolved (and were observed) and the final
    /// segment denotes `trait_` (not `Self`), before lowering final-segment
    /// generic arguments.
    Trait {
        trait_: Trait<'db>,
        nameres: NameRes<'db>,
        path: PathId<'db>,
    },
    /// The path resolved to something other than a trait (including bare
    /// `Self`), already observed.
    NonTrait(PathRes<'db>),
}

/// Resolves `path` written where a trait is expected up to its final segment,
/// using the exact same non-final segment resolution and tail name lookup as
/// [`resolve_trait_path_with_observer_and_minter`], stopping right before
/// lowering the final segment's generic arguments when the target is a trait.
fn resolve_trait_path_head<'db, F>(
    db: &'db dyn HirAnalysisDb,
    path: PathId<'db>,
    scope: ScopeId<'db>,
    assumptions: PredicateListId<'db>,
    observer: &mut F,
    lowering_cx: &LoweringContext<'db>,
    reports: Option<&WrittenPathReports<'db>>,
) -> PathResolutionResult<'db, TraitPathHead<'db>>
where
    F: FnMut(PathId<'db>, &PathRes<'db>, bool),
{
    let is_trait = |kind| matches!(kind, NameResKind::Scope(ScopeId::Item(ItemKind::Trait(_))));
    let definition = resolve_type_path_definition(db, path, scope);
    if let Some(outer) =
        definition.and_then(|definition| shadowed_trait(db, path, scope, definition))
    {
        let NameResKind::Scope(ScopeId::Item(ItemKind::Trait(trait_))) = outer.kind else {
            unreachable!();
        };
        return Ok(TraitPathHead::Trait {
            trait_,
            nameres: outer.clone(),
            path,
        });
    }

    let path = match definition {
        Some(kind) if !is_trait(kind) => PathId::new(
            db,
            PathKind::Ident {
                ident: path.ident(db),
                generic_args: GenericArgListId::none(db),
            },
            path.parent(db),
        ),
        _ => path,
    };
    let mut obs = |p: PathId<'db>, res: &mut PathRes<'db>, assoc_trait_nameable| {
        observer(p, res, assoc_trait_nameable);
        lowering_cx.record_resolution(p, res);
    };
    let parent_res = path
        .parent(db)
        .map(|parent| {
            resolve_path_impl(
                db,
                parent,
                scope,
                assumptions,
                false,
                false,
                true,
                reports,
                &mut obs,
                lowering_cx,
            )
        })
        .transpose()?;
    let cx = SegmentResolveCx {
        scope,
        assumptions,
        lowering_cx,
        resolve_tail_as_value: false,
        is_tail: true,
        reports,
    };
    let mut assoc_trait_nameable = false;
    let mut head = resolve_segment_inner::<TraitPathHead<'db>>(
        db,
        path,
        parent_res,
        cx,
        &mut false,
        Some(&mut assoc_trait_nameable),
    )?;
    if let TraitPathHead::NonTrait(res) = &mut head {
        obs(path, res, assoc_trait_nameable);
    }
    Ok(head)
}

/// Outcome of resolving a trait-family path's head before checking its final
/// segment's generic arguments.
pub(crate) enum FamilyTraitHead<'db> {
    Trait(Trait<'db>),
    NonTrait(PathRes<'db>),
}

/// Resolution of a trait-family path's head along with the first invisible
/// segment encountered on the path, if any.
pub(crate) struct FamilyTraitHeadResolution<'db> {
    pub head: PathResolutionResult<'db, FamilyTraitHead<'db>>,
    pub invisible: Option<(PathId<'db>, Option<DynLazySpan<'db>>)>,
    pub applications: Vec<SegmentApplicationFault<'db>>,
    pub blocked_member: bool,
}

#[derive(Default)]
struct WrittenPathReports<'db> {
    applications: std::cell::RefCell<Vec<SegmentApplicationFault<'db>>>,
    blocked_member: std::cell::Cell<bool>,
}

pub(crate) struct SegmentApplicationFault<'db> {
    pub segment: PathId<'db>,
    pub argument: Option<usize>,
    pub cause: InvalidCause<'db>,
}

impl<'db> WrittenPathReports<'db> {
    fn application(
        &self,
        segment: PathId<'db>,
        argument: Option<usize>,
        cause: &InvalidCause<'db>,
    ) {
        self.applications
            .borrow_mut()
            .push(SegmentApplicationFault {
                segment,
                argument,
                cause: cause.clone(),
            });
    }
}

/// Resolves a trait-family path up to its final segment through the shared
/// [`resolve_trait_path_head`] helper and records the first invisible segment
/// across ancestors and the final segment.
pub(crate) fn resolve_family_trait_head<'db>(
    db: &'db dyn HirAnalysisDb,
    path: PathId<'db>,
    scope: ScopeId<'db>,
    assumptions: PredicateListId<'db>,
    lowering_cx: &LoweringContext<'db>,
) -> FamilyTraitHeadResolution<'db> {
    let mut invisible = None;
    let reports = WrittenPathReports::default();
    let mut check_visibility = |p: PathId<'db>, reso: &PathRes<'db>, assoc_trait_nameable| {
        if invisible.is_none() {
            invisible = segment_visibility_error(db, p, reso, assoc_trait_nameable, scope);
        }
    };
    let head = match resolve_trait_path_head(
        db,
        path,
        scope,
        assumptions,
        &mut check_visibility,
        lowering_cx,
        Some(&reports),
    ) {
        Ok(TraitPathHead::Trait { trait_, path, .. }) => {
            if invisible.is_none() && !is_scope_visible_from(db, trait_.scope(), scope) {
                invisible = Some((path, trait_.scope().name_span(db)));
            }
            Ok(FamilyTraitHead::Trait(trait_))
        }
        Ok(TraitPathHead::NonTrait(res)) => Ok(FamilyTraitHead::NonTrait(res)),
        Err(err) => Err(err),
    };
    FamilyTraitHeadResolution {
        head,
        invisible,
        applications: reports.applications.into_inner(),
        blocked_member: reports.blocked_member.get(),
    }
}

/// Whether `path`, written where a trait is expected in `scope`, denotes a
/// trait that may be referred to here, answered by construction by the single
/// [`resolve_trait_path_head`] helper that
/// [`resolve_trait_path_with_observer_and_minter`] calls, without lowering or
/// completing the final segment's generic arguments.
pub(crate) fn resolve_valid_trait_path<'db>(
    db: &'db dyn HirAnalysisDb,
    path: PathId<'db>,
    scope: ScopeId<'db>,
    assumptions: PredicateListId<'db>,
    lowering_cx: &LoweringContext<'db>,
) -> Option<Trait<'db>> {
    match resolve_trait_path_head(
        db,
        path,
        scope,
        assumptions,
        &mut |_, res, _| lowering_cx.record_const_resolution(db, res),
        lowering_cx,
        None,
    ) {
        Ok(TraitPathHead::Trait { trait_, .. }) => Some(trait_),
        _ => None,
    }
}

/// Resolves `path` written where a trait is expected.
///
/// What the path names is looked up before any generic args are lowered
/// against it. A trait path can never name an associated type, but an
/// associated type of an enclosing trait lexically shadows a same-named trait
/// (`trait Abi { type Decoder: Decoder<Self> }`). A bare ident naming such an
/// associated type is looked up from outside the shadowing trait instead,
/// while its generic args are still lowered in `scope`, so they can reference
/// the trait's own generic params. A path naming anything else that isn't a
/// trait is resolved without its generic args, so it's reported as not being
/// a trait rather than for the args that thing doesn't take.
pub(crate) fn resolve_trait_path_with_observer_and_minter<'db, F>(
    db: &'db dyn HirAnalysisDb,
    path: PathId<'db>,
    scope: ScopeId<'db>,
    assumptions: PredicateListId<'db>,
    observer: &mut F,
    lowering_cx: &LoweringContext<'db>,
) -> PathResolutionResult<'db, PathRes<'db>>
where
    F: FnMut(PathId<'db>, &PathRes<'db>),
{
    match resolve_trait_path_head(
        db,
        path,
        scope,
        assumptions,
        &mut |path, res, _| observer(path, res),
        lowering_cx,
        None,
    )? {
        TraitPathHead::Trait { nameres, path, .. } => {
            let res =
                resolve_name_res_with_minter(db, &nameres, path, scope, assumptions, lowering_cx)?;
            observer(path, &res);
            lowering_cx.record_resolution(path, &res);
            Ok(res)
        }
        TraitPathHead::NonTrait(res) => Ok(res),
    }
}

/// How a path written where a type is expected chooses between the type and
/// the value its last segment can name.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash, salsa::SalsaValue)]
pub(crate) enum TypePosition {
    /// A type. The path names a value only when it names no type.
    Type,
    /// A generic argument, which is syntactically ambiguous: `N` in
    /// `String<N>` is the constant it names, and otherwise a type.
    GenericArg,
}

/// Resolves `path`, written in a type `position`, once. Its parent segments
/// are resolved a single time and only its last segment is tried in each
/// namespace: resolving the whole path again would lower every generic
/// argument nested in it again, doubling the work at each nesting level.
pub(crate) fn resolve_type_position_path_with_minter<'db>(
    db: &'db dyn HirAnalysisDb,
    path: PathId<'db>,
    scope: ScopeId<'db>,
    assumptions: PredicateListId<'db>,
    position: TypePosition,
    lowering_cx: &LoweringContext<'db>,
) -> PathResolutionResult<'db, PathRes<'db>> {
    let mut observer = |path: PathId<'db>, res: &mut PathRes<'db>, _| {
        lowering_cx.record_resolution(path, res);
        lowering_cx.record_const_resolution(db, res);
    };
    let parent_res = path
        .parent(db)
        .map(|parent| {
            resolve_path_impl(
                db,
                parent,
                scope,
                assumptions,
                false,
                false,
                false,
                None,
                &mut observer,
                lowering_cx,
            )
        })
        .transpose()?;
    let resolve_tail = |as_value, decided_by_value: &mut bool| {
        resolve_segment(
            db,
            path,
            parent_res.clone(),
            scope,
            assumptions,
            as_value,
            true,
            lowering_cx,
            decided_by_value,
            None,
            None,
        )
        .inspect(|res| lowering_cx.record_resolution(path, res))
    };
    let not_found = |res: &PathResolutionResult<'db, PathRes<'db>>| {
        res.as_ref()
            .is_err_and(|err| matches!(err.kind, PathResErrorKind::NotFound { .. }))
    };
    match position {
        TypePosition::Type => {
            let ty = resolve_tail(false, &mut false);
            // When neither is found, the type's error is the one to report.
            if not_found(&ty)
                && let Ok(value) = resolve_tail(true, &mut false)
            {
                Ok(value)
            } else {
                ty
            }
        }
        TypePosition::GenericArg => {
            let mut decided_by_value = false;
            let value = resolve_tail(true, &mut decided_by_value);
            // An outcome no value-only branch decided is the type's as well. A
            // value that is not a constant, such as a function, gives way to a
            // type of the same name; every value-only branch precedes the type
            // namespace's lowering, so resolving the segment as a type then
            // repeats none of it.
            let settled = !decided_by_value
                || value.as_ref().is_ok_and(|res| match res {
                    PathRes::Ty(_)
                    | PathRes::Const(..)
                    | PathRes::TraitConst(..)
                    | PathRes::InherentConst(..) => true,
                    PathRes::EnumVariant(variant) => variant.ty.is_unit_variant_only_enum(db),
                    _ => false,
                });
            if settled {
                value
            } else {
                let ty = resolve_tail(false, &mut false);
                if not_found(&ty) { value } else { ty }
            }
        }
    }
    .inspect(|res| lowering_cx.record_const_resolution(db, res))
}

/// Visits the paths written in `ty`, which is written at `position`, each
/// before the types written in it, until `visit` returns a value. Each is
/// visited with its position and, when `span` is `ty`'s span, its own.
struct WrittenPathWalk {
    into_families: bool,
    saw_family: bool,
}

impl WrittenPathWalk {
    fn new(into_families: bool) -> Self {
        Self {
            into_families,
            saw_family: false,
        }
    }
}

fn find_written_path<'db, R>(
    db: &'db dyn HirAnalysisDb,
    ty: TypeId<'db>,
    position: TypePosition,
    span: Option<LazyTySpan<'db>>,
    walk: &mut WrittenPathWalk,
    visit: &mut impl FnMut(PathId<'db>, TypePosition, Option<LazyPathSpan<'db>>) -> Option<R>,
) -> Option<R> {
    match ty.data(db) {
        TypeKind::Ptr(inner) => find_written_path(
            db,
            inner.to_opt()?,
            TypePosition::Type,
            span.map(|span| span.into_ptr_type().pointee()),
            walk,
            visit,
        ),
        TypeKind::Mode(_, inner) => find_written_path(
            db,
            inner.to_opt()?,
            TypePosition::Type,
            span.map(|span| span.into_mode_type().inner()),
            walk,
            visit,
        ),
        TypeKind::Array(elem, _) => find_written_path(
            db,
            elem.to_opt()?,
            TypePosition::Type,
            span.map(|span| span.into_array_type().elem()),
            walk,
            visit,
        ),
        TypeKind::Tuple(elems) => elems.data(db).iter().enumerate().find_map(|(idx, elem)| {
            find_written_path(
                db,
                elem.to_opt()?,
                TypePosition::Type,
                span.clone().map(|span| span.into_tuple_type().elem_ty(idx)),
                walk,
                visit,
            )
        }),
        TypeKind::Path(path) => {
            let path = path.to_opt()?;
            let path_span = span.map(|span| span.into_path_type().path());
            if let Some(found) = visit(path, position, path_span.clone()) {
                return Some(found);
            }
            find_segment_written_path(db, path, path_span, walk, false, visit)
        }
        // The family head is a trait. Only its written descendants are types.
        TypeKind::TraitFamily(reference) if walk.into_families => {
            walk.saw_family = true;
            let path = reference.to_opt()?.path(db).to_opt()?;
            let path_span = span.map(|span| span.into_trait_family_type().trait_ref().path());
            find_segment_written_path(db, path, path_span, walk, true, visit)
        }
        TypeKind::Expr(_, generic_args) => {
            let args_span = span.map(|s| s.into_call_type().generic_args());
            generic_args
                .data(db)
                .iter()
                .enumerate()
                .find_map(|(idx, arg)| {
                    let arg_span = args_span.clone().map(|s| s.arg(idx));
                    match arg {
                        GenericArg::Type(ty_arg) => find_written_path(
                            db,
                            ty_arg.ty.to_opt()?,
                            TypePosition::Type,
                            arg_span.map(|s| s.into_type_arg().ty()),
                            walk,
                            visit,
                        ),
                        _ => None,
                    }
                })
        }
        TypeKind::Never | TypeKind::TraitFamily(_) => None,
    }
}

fn find_segment_written_path<'db, R>(
    db: &'db dyn HirAnalysisDb,
    path: PathId<'db>,
    span: Option<LazyPathSpan<'db>>,
    walk: &mut WrittenPathWalk,
    trait_path: bool,
    visit: &mut impl FnMut(PathId<'db>, TypePosition, Option<LazyPathSpan<'db>>) -> Option<R>,
) -> Option<R> {
    successors(Some(path), |segment| segment.parent(db)).find_map(|segment| {
        let segment_span = span
            .clone()
            .map(|span| span.segment(segment.segment_index(db)));
        match segment.kind(db) {
            PathKind::QualifiedType { type_, trait_ } => {
                let qualifier = segment_span.map(|span| span.qualified_type());
                find_written_path(
                    db,
                    type_,
                    TypePosition::Type,
                    qualifier.clone().map(|span| span.ty()),
                    walk,
                    visit,
                )
                .or_else(|| {
                    if !trait_path {
                        return None;
                    }
                    find_segment_written_path(
                        db,
                        trait_.path(db).to_opt()?,
                        qualifier.map(|span| span.trait_qualifier().path()),
                        walk,
                        true,
                        visit,
                    )
                })
            }
            PathKind::Type(type_) => find_written_path(
                db,
                type_,
                TypePosition::Type,
                segment_span.map(|span| span.ty()),
                walk,
                visit,
            ),
            PathKind::Ident { generic_args, .. } | PathKind::BoundItem { generic_args, .. } => {
                generic_args
                    .data(db)
                    .iter()
                    .enumerate()
                    .find_map(|(idx, arg)| {
                        let span = segment_span
                            .clone()
                            .map(|span| span.generic_args().arg(idx));
                        let (ty, position, span) = match arg {
                            GenericArg::Type(arg) => (
                                arg.ty,
                                TypePosition::GenericArg,
                                span.map(|span| span.into_type_arg().ty()),
                            ),
                            GenericArg::AssocType(binding) if trait_path => (
                                binding.ty,
                                TypePosition::Type,
                                span.map(|span| span.into_assoc_type_arg().ty()),
                            ),
                            _ => return None,
                        };
                        find_written_path(db, ty.to_opt()?, position, span, walk, visit)
                    })
            }
        }
    })
}

/// The first path written in `arg`, a type argument or associated type
/// binding of a trait path, that names no type where it is written: the
/// `nth` that `find_written_path` visits there, with what it names instead or
/// why it does not resolve. An argument, unlike a binding, may name a
/// constant, as a type's generic argument may. With `into_families`, the walk
/// goes into the trait arguments and bindings of a family.
fn trait_arg_path_error<'db>(
    db: &'db dyn HirAnalysisDb,
    arg: &GenericArg<'db>,
    scope: ScopeId<'db>,
    assumptions: PredicateListId<'db>,
    lowering_cx: &LoweringContext<'db>,
    walk: &mut WrittenPathWalk,
) -> Option<(usize, PathResolutionResult<'db, PathRes<'db>>)> {
    let (ty, position) = match arg {
        GenericArg::Type(ty_arg) => (ty_arg.ty, TypePosition::GenericArg),
        GenericArg::AssocType(binding) => (binding.ty, TypePosition::Type),
        GenericArg::Const(_) | GenericArg::Mode(_) | GenericArg::Infer | GenericArg::Kind(_) => {
            return None;
        }
    };
    let mut visited = 0;
    find_written_path(
        db,
        ty.to_opt()?,
        position,
        None,
        walk,
        &mut |arg_path, position, _| {
            let nth = visited;
            visited += 1;
            match resolve_path_with_minter(db, arg_path, scope, assumptions, false, lowering_cx) {
                Ok(PathRes::Ty(_) | PathRes::TyAlias(..)) => None,
                // Pending paths have a slot in the lowered trait reference.
                // Wrapping them in TraitGenericArgType here would discard
                // the entire candidate before argument completion.
                Err(PathResError {
                    kind: PathResErrorKind::PendingDependency(_),
                    ..
                }) => None,
                result if position == TypePosition::GenericArg => {
                    match lower_type_position_path(
                        db,
                        arg_path,
                        scope,
                        assumptions,
                        position,
                        lowering_cx,
                    ) {
                        Ok(ty) if ty.is_const_ty(db) => None,
                        Ok(_) => Some((nth, result)),
                        // Why it names nothing as an argument, which may be a
                        // constant, not only why it names no type.
                        Err(err) => Some((nth, Err(err))),
                    }
                }
                result => Some((nth, result)),
            }
        },
    )
}

/// The diagnostic for the first path written in the `arg_idx`th generic
/// argument of trait path `path` that names no type, as resolving the trait
/// path reports it. A family written in the argument is not entered: the check
/// of the written type visits it, so each name is reported once.
pub(crate) fn trait_arg_path_diag<'db>(
    db: &'db dyn HirAnalysisDb,
    path: PathId<'db>,
    path_span: LazyPathSpan<'db>,
    arg_idx: usize,
    scope: ScopeId<'db>,
    assumptions: PredicateListId<'db>,
    lowering_cx: &LoweringContext<'db>,
) -> Option<TyDiagCollection<'db>> {
    let arg = path.generic_args(db).data(db).get(arg_idx)?;
    let (nth, result) = trait_arg_path_error(
        db,
        arg,
        scope,
        assumptions,
        lowering_cx,
        &mut WrittenPathWalk::new(false),
    )?;
    PathResError::new(
        PathResErrorKind::TraitGenericArgType {
            arg_idx,
            nth,
            into_families: false,
            result: Box::new(result),
        },
        path,
    )
    .into_diag(db, path, path_span, ExpectedPathKind::Trait)
}

#[allow(clippy::too_many_arguments)]
fn resolve_path_impl<'db, F>(
    db: &'db dyn HirAnalysisDb,
    path: PathId<'db>,
    scope: ScopeId<'db>,
    assumptions: PredicateListId<'db>,
    resolve_tail_as_value: bool,
    is_tail: bool,
    track_assoc_trait: bool,
    reports: Option<&WrittenPathReports<'db>>,
    observer: &mut F,
    lowering_cx: &LoweringContext<'db>,
) -> PathResolutionResult<'db, PathRes<'db>>
where
    F: FnMut(PathId<'db>, &mut PathRes<'db>, bool),
{
    let parent_res = path
        .parent(db)
        .map(|path| {
            resolve_path_impl(
                db,
                path,
                scope,
                assumptions,
                resolve_tail_as_value,
                false,
                track_assoc_trait,
                reports,
                observer,
                lowering_cx,
            )
        })
        .transpose()?;
    let mut assoc_trait_nameable = false;
    let mut res = resolve_segment(
        db,
        path,
        parent_res,
        scope,
        assumptions,
        resolve_tail_as_value,
        is_tail,
        lowering_cx,
        &mut false,
        track_assoc_trait.then_some(&mut assoc_trait_nameable),
        reports,
    )?;
    observer(path, &mut res, assoc_trait_nameable);
    Ok(res)
}

#[derive(Clone, Copy)]
struct SegmentResolveCx<'a, 'db> {
    scope: ScopeId<'db>,
    assumptions: PredicateListId<'db>,
    lowering_cx: &'a LoweringContext<'db>,
    resolve_tail_as_value: bool,
    is_tail: bool,
    reports: Option<&'a WrittenPathReports<'db>>,
}

trait SegmentOutput<'db>: Sized {
    fn resolved(res: PathRes<'db>) -> Self;
    fn finish_name_res(
        db: &'db dyn HirAnalysisDb,
        res: NameRes<'db>,
        path: PathId<'db>,
        cx: SegmentResolveCx<'_, 'db>,
    ) -> PathResolutionResult<'db, Self>;
}

impl<'db> SegmentOutput<'db> for PathRes<'db> {
    fn resolved(res: PathRes<'db>) -> Self {
        res
    }

    fn finish_name_res(
        db: &'db dyn HirAnalysisDb,
        res: NameRes<'db>,
        path: PathId<'db>,
        cx: SegmentResolveCx<'_, 'db>,
    ) -> PathResolutionResult<'db, Self> {
        if let Some(reports) = cx.reports {
            resolve_name_res_reporting(
                db,
                &res,
                path,
                cx.scope,
                cx.assumptions,
                cx.lowering_cx,
                |argument, cause| reports.application(path, argument, cause),
            )
        } else {
            resolve_name_res_with_minter(db, &res, path, cx.scope, cx.assumptions, cx.lowering_cx)
        }
    }
}

impl<'db> SegmentOutput<'db> for TraitPathHead<'db> {
    fn resolved(res: PathRes<'db>) -> Self {
        TraitPathHead::NonTrait(res)
    }

    fn finish_name_res(
        db: &'db dyn HirAnalysisDb,
        res: NameRes<'db>,
        path: PathId<'db>,
        cx: SegmentResolveCx<'_, 'db>,
    ) -> PathResolutionResult<'db, Self> {
        if let NameResKind::Scope(ScopeId::Item(ItemKind::Trait(trait_))) = res.kind
            && !path.is_self_ty(db)
        {
            return Ok(TraitPathHead::Trait {
                trait_,
                nameres: res,
                path,
            });
        }
        resolve_name_res_with_minter(db, &res, path, cx.scope, cx.assumptions, cx.lowering_cx)
            .map(TraitPathHead::NonTrait)
    }
}

/// Resolves the last segment of `path`, given its parent's resolution. Sets
/// `decided_by_value` when a branch that only the value namespace takes
/// decides the outcome; otherwise the outcome is the type namespace's too.
#[allow(clippy::too_many_arguments)]
fn resolve_segment<'db>(
    db: &'db dyn HirAnalysisDb,
    path: PathId<'db>,
    parent_res: Option<PathRes<'db>>,
    scope: ScopeId<'db>,
    assumptions: PredicateListId<'db>,
    resolve_tail_as_value: bool,
    is_tail: bool,
    lowering_cx: &LoweringContext<'db>,
    decided_by_value: &mut bool,
    assoc_trait_nameable: Option<&mut bool>,
    reports: Option<&WrittenPathReports<'db>>,
) -> PathResolutionResult<'db, PathRes<'db>> {
    let cx = SegmentResolveCx {
        scope,
        assumptions,
        lowering_cx,
        resolve_tail_as_value,
        is_tail,
        reports,
    };
    resolve_segment_inner::<PathRes<'db>>(
        db,
        path,
        parent_res,
        cx,
        decided_by_value,
        assoc_trait_nameable,
    )
}

struct AssociatedTypeCandidate<'db> {
    instance: TraitInstId<'db>,
    applied: TyId<'db>,
    normalized: TyId<'db>,
    nameable: bool,
    faults: Vec<SegmentApplicationFault<'db>>,
    operands: Vec<(TyId<'db>, Option<TyId<'db>>)>,
}

#[inline(never)]
fn resolve_segment_inner<'db, Out: SegmentOutput<'db>>(
    db: &'db dyn HirAnalysisDb,
    path: PathId<'db>,
    parent_res: Option<PathRes<'db>>,
    cx: SegmentResolveCx<'_, 'db>,
    decided_by_value: &mut bool,
    assoc_trait_nameable: Option<&mut bool>,
) -> PathResolutionResult<'db, Out> {
    let SegmentResolveCx {
        scope,
        assumptions,
        lowering_cx,
        resolve_tail_as_value,
        is_tail,
        ..
    } = cx;
    if let Some(PathRes::Mod(ScopeId::Item(ItemKind::Mod(module)))) = parent_res
        && module.is_pending_mod(db)
    {
        return Err(PathResError::new(
            PathResErrorKind::PendingDependency(module),
            path,
        ));
    }
    if let PathKind::Type(type_) = path.kind(db) {
        if path.parent(db).is_some() {
            return Err(PathResError::new(
                PathResErrorKind::InvalidPathSegment(PathRes::Ty(TyId::invalid(
                    db,
                    InvalidCause::Other,
                ))),
                path,
            ));
        }
        let ty = lower_hir_ty_with_minter(db, type_, scope, assumptions, lowering_cx);
        return Ok(Out::resolved(PathRes::Ty(ty)));
    }
    if let PathKind::BoundItem { item, .. } = path.kind(db) {
        let target_scope = match item {
            crate::hir_def::BoundTarget::Authored(scope) => scope.resolve(db),
            crate::hir_def::BoundTarget::Primitive(prim) => {
                return Out::finish_name_res(db, NameRes::new_prim(prim), path, cx);
            }
        };
        let res = NameRes::new_from_scope(
            target_scope,
            NameDomain::TYPE | NameDomain::VALUE,
            super::name_resolver::NameDerivation::Def,
        );
        return Out::finish_name_res(db, res, path, cx);
    }

    if let PathKind::QualifiedType { type_, trait_ } = path.kind(db) {
        if path.parent(db).is_some() {
            return Err(PathResError::new(
                PathResErrorKind::InvalidPathSegment(PathRes::Ty(TyId::invalid(
                    db,
                    InvalidCause::Other,
                ))),
                path,
            ));
        }
        // A path keeps the error that its single resolution reports, rather
        // than being resolved again to recover it.
        let ty = match type_.data(db) {
            TypeKind::Path(Partial::Present(ty_path)) => lower_type_position_path(
                db,
                *ty_path,
                scope,
                assumptions,
                TypePosition::Type,
                lowering_cx,
            )
            .map_err(|inner| match inner.kind {
                PathResErrorKind::PendingDependency(_) => inner,
                _ => PathResError {
                    kind: PathResErrorKind::QualifiedTypeType(Box::new(Err(inner))),
                    failed_at: path,
                },
            })?,
            _ => lower_hir_ty_with_minter(db, type_, scope, assumptions, lowering_cx),
        };
        if let Some(InvalidCause::NotAType(res)) = ty.invalid_cause(db) {
            return Err(PathResError::new(
                PathResErrorKind::QualifiedTypeType(Box::new(Ok(res))),
                path,
            ));
        }
        let trait_inst_result = match lowering_cx.const_bodies() {
            ConstBodyLowering::Eager => lower_trait_ref(db, ty, trait_, scope, assumptions, None),
            ConstBodyLowering::Deferred => {
                lower_trait_ref_with_minter(db, ty, trait_, scope, assumptions, None, lowering_cx)
            }
        };
        let trait_inst = match trait_inst_result {
            Ok(inst) => inst,
            Err(err) => {
                let trait_path = trait_.path(db).to_opt().unwrap_or(path);
                let err = match err {
                    TraitRefLowerError::PathResError(e)
                        if matches!(e.kind, PathResErrorKind::PendingDependency(_)) =>
                    {
                        e
                    }
                    TraitRefLowerError::PathResError(e) => PathResError {
                        kind: PathResErrorKind::QualifiedTypeTrait(Box::new(Err(e))),
                        failed_at: path,
                    },
                    TraitRefLowerError::InvalidDomain(res) => PathResError::new(
                        PathResErrorKind::QualifiedTypeTrait(Box::new(Ok(res))),
                        trait_path,
                    ),
                    TraitRefLowerError::SelfKindMismatch { expected, actual } => PathResError::new(
                        PathResErrorKind::QualifiedTypeTrait(Box::new(Err(PathResError::new(
                            PathResErrorKind::ArgKindMisMatch {
                                expected,
                                given: actual,
                            },
                            trait_path,
                        )))),
                        path,
                    ),
                    TraitRefLowerError::Cycle => PathResError::new(
                        PathResErrorKind::InfiniteBoundRecursion {
                            context: "qualified trait reference",
                        },
                        path,
                    ),
                    TraitRefLowerError::UnsafeLocalBoundBlanketImpl
                    | TraitRefLowerError::Ignored => PathResError::parse_err(trait_path),
                };
                return Err(err);
            }
        };

        let qualified_ty = TyId::qualified_ty(db, trait_inst);
        return Ok(Out::resolved(PathRes::Ty(qualified_ty)));
    }

    let Some(ident) = path.ident(db).to_opt() else {
        return Err(PathResError::parse_err(path));
    };

    let parent_scope = parent_res
        .as_ref()
        .and_then(|r| r.as_scope(db))
        .unwrap_or(scope);

    match parent_res {
        Some(PathRes::Ty(ty) | PathRes::TyAlias(_, ty, _)) => {
            return resolve_type_member(
                db,
                path,
                ident,
                ty,
                parent_res,
                cx,
                decided_by_value,
                assoc_trait_nameable,
            )
            .map(Out::resolved);
        }

        Some(
            PathRes::Func(_)
            | PathRes::EnumVariant(..)
            | PathRes::TraitConst(..)
            | PathRes::InherentConst(..)
            | PathRes::TraitMethod(..),
        ) => {
            return Err(PathResError::new(
                PathResErrorKind::InvalidPathSegment(parent_res.unwrap()),
                path,
            ));
        }
        Some(PathRes::FuncParam(..) | PathRes::Method(..)) => unreachable!(),
        Some(PathRes::Trait(trait_inst)) => {
            if is_tail
                && resolve_tail_as_value
                && let Some(&method) = trait_inst.def(db).method_defs(db).get(&ident)
            {
                *decided_by_value = true;
                return Ok(Out::resolved(PathRes::TraitMethod(trait_inst, method)));
            }
        }
        Some(PathRes::Const(..) | PathRes::Mod(_)) | None => {}
    };

    let query_scope = if parent_res.is_none()
        && !path.is_self_ty(db)
        && let Some(origin) = path.local_quote_origin(db)
    {
        if let Some(ident) = path.ident(db).to_opt()
            && let Some(param_scope) = enclosing_quote_frame_generic_param_scope(
                db,
                parent_scope,
                ident,
                origin.frame_id,
                is_tail && resolve_tail_as_value,
            )
        {
            param_scope
        } else if let Some(gen_mod_scope) = enclosing_generated_item_mod_scope(db, parent_scope)
            && let Some(ident) = path.ident(db).to_opt()
        {
            let local_dir = QueryDirective::for_scope(db, gen_mod_scope).disallow_lex();
            let local_q = EarlyNameQueryId::new(db, ident, gen_mod_scope, local_dir);
            let local_bucket = resolve_query(db, local_q);
            let same_fragment_hit = if is_tail && resolve_tail_as_value {
                local_bucket
                    .pick(NameDomain::VALUE)
                    .as_ref()
                    .ok()
                    .is_some_and(|r| {
                        quote_head_matches_generated_mod(
                            db,
                            ident,
                            r,
                            origin.frame_id,
                            parent_scope,
                        )
                    })
                    || local_bucket
                        .pick(NameDomain::TYPE)
                        .as_ref()
                        .ok()
                        .is_some_and(|r| {
                            quote_head_matches_generated_mod(
                                db,
                                ident,
                                r,
                                origin.frame_id,
                                parent_scope,
                            )
                        })
            } else {
                local_bucket
                    .pick(NameDomain::TYPE)
                    .as_ref()
                    .ok()
                    .is_some_and(|r| {
                        quote_head_matches_generated_mod(
                            db,
                            ident,
                            r,
                            origin.frame_id,
                            parent_scope,
                        )
                    })
            };
            if same_fragment_hit {
                gen_mod_scope
            } else {
                origin.producer.resolve(db)
            }
        } else {
            origin.producer.resolve(db)
        }
    } else {
        parent_scope
    };
    let quoted_same_gen_root = match parent_res {
        Some(PathRes::Mod(p_mod)) => path.root_quote_origin(db).and_then(|origin| {
            let gen_root = nearest_generated_root_mod(db, scope)?;
            (nearest_generated_root_mod(db, p_mod) == Some(gen_root)).then_some((origin, gen_root))
        }),
        _ => None,
    };
    let is_blocked = |r: &NameRes<'db>| {
        quoted_same_gen_root.is_some_and(|(origin, gen_root)| {
            is_blocked_quoted_mod_member(db, path, r, origin, gen_root)
        })
    };
    let domain = if is_tail && resolve_tail_as_value {
        NameDomain::VALUE
    } else {
        NameDomain::TYPE
    };
    let bucket = crate::core::meta_pending::lookup(db, make_query(db, path, query_scope), domain)
        .map_err(|module| {
        PathResError::new(PathResErrorKind::PendingDependency(module), path)
    })?;
    let value = (is_tail && resolve_tail_as_value).then(|| match bucket.pick(NameDomain::VALUE) {
        Ok(r) if is_blocked(r) => Err(NameResolutionError::NotFound),
        other => other.clone(),
    });
    let res = if let Some(Ok(res)) = value {
        *decided_by_value = true;
        res
    } else {
        let type_res = match pick_type_domain_from_bucket(parent_res, bucket, path) {
            Ok(r) if is_blocked(&r) => Err(PathResError::from_name_res_error(
                NameResolutionError::NotFound,
                path,
            )),
            other => other,
        };
        match type_res {
            // A value that can't be told apart is the error when no type has
            // the name: the name isn't missing.
            Err(PathResError {
                kind: PathResErrorKind::NotFound { .. },
                ..
            }) if let Some(Err(
                err @ (NameResolutionError::Ambiguous(_) | NameResolutionError::Conflict(..)),
            )) = value =>
            {
                *decided_by_value = true;
                return Err(PathResError::from_name_res_error(err, path));
            }
            res => res?,
        }
    };
    Out::finish_name_res(db, res, path, cx)
}

// Associated lookup can retain candidates and their written faults. Keep those
// locals in this branch, away from recursive lowering of bare type names.
#[allow(clippy::too_many_arguments)]
#[inline(never)]
fn resolve_type_member<'db>(
    db: &'db dyn HirAnalysisDb,
    path: PathId<'db>,
    ident: IdentId<'db>,
    ty: TyId<'db>,
    parent_res: Option<PathRes<'db>>,
    cx: SegmentResolveCx<'_, 'db>,
    decided_by_value: &mut bool,
    assoc_trait_nameable: Option<&mut bool>,
) -> PathResolutionResult<'db, PathRes<'db>> {
    let SegmentResolveCx {
        scope,
        assumptions,
        lowering_cx,
        resolve_tail_as_value,
        is_tail,
        reports,
    } = cx;
    let report_application = |index, cause: &InvalidCause<'db>| {
        if let Some(reports) = reports {
            reports.application(path, Some(index), cause);
        }
    };
    // Qualification and lexical Self choose the projection. Both still apply
    // the arguments written on the associated item.
    let apply_assoc = |assoc_ty| {
        if let Some(res) = assoc_at_mode_arg(db, assoc_ty, path, report_application) {
            return Ok(PathRes::Ty(res?));
        }
        let seg_args = lower_generic_arg_list(
            db,
            path.generic_args(db),
            None,
            scope,
            assumptions,
            lowering_cx,
        );
        let mut faults = Vec::new();
        let mut obs = crate::analysis::semantic::access::trust::EvalObservations::EMPTY;
        let assoc_ty = TyId::foldl_reporting_operands_with_observations(
            db,
            assoc_ty,
            &seg_args,
            |index, cause| {
                if reports.is_some() {
                    faults.push((index, cause.clone()));
                }
            },
            |arg, expected| lowering_cx.record_const_operand(db, arg, expected),
            &mut obs,
        );
        lowering_cx.record_observations(db, obs);
        if let TyData::Invalid(InvalidCause::TooManyGenericArgs { expected, given }) =
            assoc_ty.data(db)
        {
            return Err(PathResError::new(
                PathResErrorKind::ArgNumMismatch {
                    expected: *expected,
                    given: *given,
                },
                path,
            ));
        }
        for (index, cause) in &faults {
            report_application(*index, cause);
        }
        Ok(PathRes::Ty(assoc_ty))
    };

    // Fast paths for qualified types `<A as Trait>::...`.
    //
    // NOTE: This must run before generic associated-const probing, otherwise
    // `<A as Trait>::CONST` can be mis-resolved with `recv_ty` set to the
    // *qualified type* instead of `A`, which then breaks downstream trait-const
    // evaluation/CTFE.
    if let TyData::QualifiedTy(trait_inst) = ty.data(db) {
        // Associated type projection
        if let Some(assoc_ty) = trait_inst.project_assoc_ty(db, ident) {
            return apply_assoc(assoc_ty);
        }

        // Associated function on a specific trait instance
        if is_tail
            && resolve_tail_as_value
            && let Some(&method) = trait_inst.def(db).method_defs(db).get(&ident)
        {
            *decided_by_value = true;
            return Ok(PathRes::TraitMethod(*trait_inst, method));
        }

        // Associated const on a specific trait instance
        if resolve_tail_as_value && trait_inst.def(db).const_(db, ident).is_some() {
            *decided_by_value = true;
            reject_generic_args(db, path)?;
            return Ok(PathRes::TraitConst(
                trait_inst.self_ty(db),
                *trait_inst,
                ident,
            ));
        }
    }

    let mut pending_alias = false;
    if ty.has_invalid(db) {
        let parent_has_args = path
            .parent(db)
            .is_some_and(|parent| parent.generic_args(db).is_given(db));
        if matches!(parent_res, Some(PathRes::TyAlias(ref alias, _, ref args)) if !parent_has_args
            && args.as_ref().is_none_or(Vec::is_empty)
            || alias.alias_to(db).skip_binder().has_invalid(db))
        {
            if ty.as_enum(db).is_none()
                || !crate::analysis::ty::visitor::has_only_pending_errors(db, ty)
            {
                return Err(PathResError::new(PathResErrorKind::InvalidGenericArg, path));
            }
            // The enum constructor determines its variants before every argument settles.
            pending_alias = true;
        }
        let is_computed_root = path
            .parent(db)
            .is_some_and(|parent| matches!(parent.kind(db), PathKind::Type(_)));
        let is_const_fault =
            first_invalid_ty_cause(db, ty).is_some_and(|cause| cause.const_eval_fault().is_some());
        if is_computed_root || (is_const_fault && matches!(parent_res, Some(PathRes::TyAlias(..))))
        {
            return Err(PathResError::new(
                PathResErrorKind::InvalidReceiverType(ty),
                path.parent(db).unwrap_or(path),
            ));
        }
    }

    // Implementations and variants are indexed by the resulting constructor.
    // Normalize computed receivers (`TyData::TypeEval`) for candidate discovery
    // while retaining the written receiver `ty` for diagnostics and call checking.
    let lookup_ty =
        if ty.contains_type_eval(db) && lowering_cx.const_bodies() == ConstBodyLowering::Eager {
            let (normalized, obs) = crate::analysis::ty::normalize::normalize_ty_with_observations(
                db,
                ty,
                scope,
                assumptions,
            );
            lowering_cx.record_observations(db, obs);
            if normalized.has_invalid(db) {
                return Err(PathResError::new(
                    PathResErrorKind::InvalidReceiverType(normalized),
                    path.parent(db).unwrap_or(path),
                ));
            }
            normalized
        } else {
            ty
        };

    // Try to resolve as an enum variant. Variants take precedence over
    // associated consts so that a const sharing a variant's name can
    // never change the meaning of `E::Variant` (the collision itself is
    // reported at the const definition).
    if let Some(enum_) = lookup_ty.as_enum(db) {
        // We need to use the concrete enum scope instead of
        // parent_scope to resolve the variants in all cases,
        // eg when parent is `Self`
        let bucket = resolve_query(db, make_query(db, path, enum_.scope()));

        if let Ok(res) = bucket.pick(NameDomain::VALUE)
            && let Some(var) = res.enum_variant()
        {
            // Generic arguments belong on the enum (`E<T>::V`).
            reject_generic_args(db, path)?;
            return Ok(PathRes::EnumVariant(ResolvedVariant {
                ty: lookup_ty,
                variant: var,
                path,
            }));
        }
    }

    if pending_alias {
        return Err(PathResError::new(PathResErrorKind::InvalidGenericArg, path));
    }

    // Try to resolve as an associated const on the receiver type
    if is_tail && resolve_tail_as_value {
        // Inherent impl consts take precedence over trait impl consts.
        // Conflicting inherent impls are rejected at their definition,
        // so resolve to the first applicable impl here.
        if let Some(impl_) =
            select_inherent_const_candidate(db, lookup_ty, ident, scope, assumptions, lowering_cx)
                .map_err(|kind| PathResError::new(kind, path))?
        {
            *decided_by_value = true;
            reject_generic_args(db, path)?;
            return Ok(PathRes::InherentConst(lookup_ty, impl_, ident));
        }

        // Probe impls across both the call-site scope and the receiver type's ingot so
        // `OtherIngotType::CONST` and `ExternalType::LOCAL_TRAIT_CONST` both resolve.
        match select_assoc_const_candidate(db, lookup_ty, ident, scope, assumptions, lowering_cx) {
            AssocConstSelection::Found(inst) => {
                *decided_by_value = true;
                reject_generic_args(db, path)?;
                // Keep the projection as Self when its constructor owns the
                // constant. Downstream checks substitute this receiver into inst.
                let base_ty = ty.base_ty(db);
                let receiver = if matches!(base_ty.data(db), TyData::AssocTy(_))
                    && (inst.self_ty(db) == base_ty || {
                        let (norm_assumptions, ext_obs) =
                            assumptions.extend_all_bounds_with_observations(db);
                        lowering_cx.record_observations(db, ext_obs);
                        let (normalized, norm_obs) = normalize_from_assumptions_with_observations(
                            db,
                            base_ty,
                            scope,
                            norm_assumptions,
                        );
                        lowering_cx.record_observations(db, norm_obs);
                        inst.self_ty(db) == normalized
                    }) {
                    inst.self_ty(db)
                } else {
                    ty
                };
                return Ok(PathRes::TraitConst(receiver, inst, ident));
            }
            AssocConstSelection::Ambiguous(traits) => {
                *decided_by_value = true;
                return Err(PathResError::new(
                    PathResErrorKind::AmbiguousAssociatedConst {
                        name: ident,
                        trait_insts: traits,
                    },
                    path,
                ));
            }
            AssocConstSelection::Pending(reason) => {
                return Err(PathResError::new(
                    PathResErrorKind::PendingMember(reason),
                    path,
                ));
            }
            AssocConstSelection::NotFound => {}
        }
    }

    // Deferred signature lowering resolves type/const shapes, not callable
    // values. Method discovery checks signatures and their hidden parameters,
    // so entering it here would make shape discovery depend on validation.
    if is_tail && resolve_tail_as_value && lowering_cx.const_bodies() == ConstBodyLowering::Eager {
        // Select from the call-site scope, as for associated consts, so impls
        // in the caller's ingot are found for a type from another ingot.
        let receiver_ty = Canonicalized::new(db, lookup_ty);
        let (selected, obs) = select_method_candidate_with_observations(
            db,
            &receiver_ty,
            ident,
            scope,
            assumptions,
            None,
        );
        lowering_cx.record_observations(db, obs);
        match selected {
            Ok(cand) => {
                *decided_by_value = true;
                return Ok(PathRes::Method(ty, cand));
            }
            Err(MethodSelectionError::NotFound) => {}
            Err(err) => {
                *decided_by_value = true;
                return Err(PathResError::method_selection(err, path));
            }
        }
    }

    // `Self::Assoc` inside an impl is always selected lexically from
    // the owning trait. Signatures preserve that projection until
    // comparison or instantiation. An associated-type definition is
    // different: its unique anchor asks us to resolve the owning
    // impl's sibling binding through the per-binding cycle query.
    let impl_self_assoc = if path.parent(db).is_some_and(|path| path.is_self_ty(db)) {
        let impl_trait = match scope {
            ScopeId::Item(ItemKind::ImplTrait(impl_trait)) => Some(impl_trait),
            _ => match scope.parent_item(db) {
                Some(ItemKind::ImplTrait(impl_trait)) => Some(impl_trait),
                _ => None,
            },
        };
        impl_trait.and_then(|impl_trait| {
            let (trait_res, header_obs) = match lowering_cx.const_bodies() {
                ConstBodyLowering::Eager => impl_trait.trait_inst_result_with_observations(db),
                ConstBodyLowering::Deferred => {
                    impl_trait.candidate_trait_inst_result_with_observations(db)
                }
            };
            lowering_cx.record_observations(db, header_obs);
            let trait_inst = trait_res.ok()?;
            if lowering_cx.impl_assoc_type() == Some(impl_trait) {
                let (assoc_ty, assoc_obs) = match lowering_cx.const_bodies() {
                    ConstBodyLowering::Eager => {
                        lower_checked_impl_assoc_ty_with_observations(db, impl_trait, ident)
                    }
                    ConstBodyLowering::Deferred => {
                        lower_candidate_impl_assoc_ty_with_observations(db, impl_trait, ident)
                    }
                };
                lowering_cx.record_observations(db, assoc_obs);
                assoc_ty.or_else(|| trait_inst.project_assoc_ty(db, ident))
            } else {
                trait_inst.project_assoc_ty(db, ident)
            }
        })
    } else {
        None
    };

    if let Some(assoc_ty) = impl_self_assoc {
        return apply_assoc(assoc_ty);
    }

    // Find raw associated types, then dedup by normalized result here.
    let impl_lookup_blocked = std::cell::Cell::new(false);
    let assoc_tys = match find_associated_type_in_mode(
        db,
        scope,
        Canonicalized::new(db, lookup_ty),
        ident,
        assumptions,
        lowering_cx,
        || impl_lookup_blocked.set(true),
    ) {
        Ok(assoc_tys) => assoc_tys,
        Err(FindAssociatedTypeError::Pending(reason)) => {
            return Err(PathResError::new(
                PathResErrorKind::PendingMember(reason),
                path,
            ));
        }
        Err(FindAssociatedTypeError::InfiniteBoundRecursion) => {
            return Err(PathResError::new(
                PathResErrorKind::InfiniteBoundRecursion {
                    context: "associated type",
                },
                path,
            ));
        }
    };

    if assoc_tys.is_empty() {
        if let Some(reports) = reports {
            reports.blocked_member.set(impl_lookup_blocked.get());
        }
        return Err(PathResError::new(
            PathResErrorKind::NotFound {
                parent: parent_res,
                bucket: NameResBucket::default(),
            },
            path,
        ));
    }

    // Deduplicate by normalized type, but preserve and return the original
    // (unnormalized) candidate to avoid prematurely collapsing projections
    // like `T::IntoIter::Item` into `T::Item`.
    let seg_args = lower_generic_arg_list(
        db,
        path.generic_args(db),
        None,
        scope,
        assumptions,
        lowering_cx,
    );
    let evidence = assoc_ty_candidate_evidence(db, lookup_ty, assumptions, lowering_cx);
    let mut dedup: IndexMap<TyId<'db>, AssociatedTypeCandidate<'db>> = IndexMap::new();
    let record_operands = lowering_cx.records_const_dependencies();
    for (inst, ty_candidate) in assoc_tys.iter().copied() {
        // A concrete type's associated shape is its projection, as
        // `<T as Tr>::Step`'s is, which its mode applies to; the
        // impl's value it normalizes to has none.
        let ty_candidate = match inst.project_assoc_ty(db, ident) {
            Some(projection)
                if *ty_candidate.kind(db) == Kind::Shape
                    && !matches!(ty_candidate.data(db), TyData::AssocTy(_)) =>
            {
                projection
            }
            _ => ty_candidate,
        };
        let mut faults = Vec::new();
        let mut operands = Vec::new();
        let mut report = |index, cause: &InvalidCause<'db>| {
            if reports.is_some() {
                faults.push(SegmentApplicationFault {
                    segment: path,
                    argument: Some(index),
                    cause: cause.clone(),
                });
            }
        };
        let applied = match assoc_at_mode_arg(db, ty_candidate, path, &mut report) {
            Some(res) => res?,
            None if seg_args.is_empty() => ty_candidate,
            None => {
                let mut obs = crate::analysis::semantic::access::trust::EvalObservations::EMPTY;
                let res = TyId::foldl_reporting_operands_with_observations(
                    db,
                    ty_candidate,
                    &seg_args,
                    &mut report,
                    |arg, expected| {
                        if record_operands {
                            operands.push((arg, expected));
                        }
                    },
                    &mut obs,
                );
                lowering_cx.record_observations(db, obs);
                res
            }
        };
        if let TyData::Invalid(InvalidCause::TooManyGenericArgs { expected, given }) =
            applied.data(db)
        {
            return Err(PathResError::new(
                PathResErrorKind::ArgNumMismatch {
                    expected: *expected,
                    given: *given,
                },
                path,
            ));
        }

        // Interpret each candidate's own equality when comparing it
        // with other candidates. Normalizing the binding-free
        // projection under all assumptions can leave conflicting
        // equalities unresolved and incorrectly merge them.
        // A shape named at a mode takes the equality at that mode.
        let mode = match applied.data(db) {
            TyData::AssocTy(assoc) => assoc.mode,
            _ => None,
        };
        let candidate_ty = match inst.bound_assoc_ty(db, AssocBinding { name: ident, mode }) {
            Some(bound) if mode.is_some() => bound,
            Some(bound) => {
                let mut obs = crate::analysis::semantic::access::trust::EvalObservations::EMPTY;
                let res = TyId::foldl_with_observations(db, bound, &seg_args, &mut obs);
                lowering_cx.record_observations(db, obs);
                res
            }
            None => applied,
        };
        let (norm, norm_obs) = crate::analysis::ty::normalize::normalize_ty_with_observations(
            db,
            candidate_ty,
            scope,
            evidence,
        );
        lowering_cx.record_observations(db, norm_obs);
        let mut candidate = AssociatedTypeCandidate {
            instance: inst,
            applied,
            normalized: norm,
            nameable: false,
            faults,
            operands,
        };
        if assoc_trait_nameable.is_some() {
            let needs_check = dedup.get(&norm).is_none_or(|existing| !existing.nameable);
            if needs_check {
                let nameable = is_scope_nameable_by_plain_path(db, inst.def(db).scope(), scope);
                match dedup.get_mut(&norm) {
                    Some(existing) if nameable => {
                        existing.nameable = true;
                    }
                    Some(_) => {}
                    None => {
                        candidate.nameable = nameable;
                        dedup.insert(norm, candidate);
                    }
                }
            }
        } else {
            dedup.entry(norm).or_insert(candidate);
        }
    }

    match dedup.len() {
        0 => unreachable!(),
        1 => {
            let (_, candidate) = dedup.into_iter().next().unwrap();
            if let Some(assoc_trait_nameable) = assoc_trait_nameable {
                *assoc_trait_nameable = candidate.nameable;
            }
            if let Some(reports) = reports {
                reports.applications.borrow_mut().extend(candidate.faults);
            }
            for (arg, expected) in candidate.operands {
                lowering_cx.record_const_operand(db, arg, expected);
            }
            Ok(PathRes::Ty(candidate.applied))
        }
        _ => {
            // Build candidate list from deduped set for diagnostics
            let candidates = dedup
                .into_iter()
                .map(|(_, candidate)| (candidate.instance, candidate.normalized))
                .collect();
            Err(PathResError::new(
                PathResErrorKind::AmbiguousAssociatedType {
                    name: ident,
                    candidates,
                },
                path,
            ))
        }
    }
}

enum AssocConstSelection<'db> {
    Pending(PendingReason),
    Found(TraitInstId<'db>),
    Ambiguous(ThinVec<TraitInstId<'db>>),
    NotFound,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
enum FindAssociatedTypeError {
    Pending(PendingReason),
    InfiniteBoundRecursion,
}

/// Maps `(impl target base type, const name)` to the inherent impls of this
/// ingot that define an associated const with that name, so const path
/// resolution doesn't have to scan every impl. A missing base indexes a pending
/// target whose known parts must be checked against the receiver.
#[salsa::tracked]
pub(crate) fn ingot_impl_const_map<'db>(
    db: &'db dyn HirAnalysisDb,
    view: crate::hir_def::IngotView<'db>,
) -> FxHashMap<(Option<TyBase<'db>>, IdentId<'db>), Vec<Impl<'db>>> {
    let mut map: FxHashMap<(Option<TyBase<'db>>, IdentId<'db>), Vec<Impl<'db>>> =
        FxHashMap::default();
    for &impl_ in view.all_impls_at(db) {
        if impl_.hir_consts(db).is_empty() {
            continue;
        }
        let base = match impl_.admissible_inherent_impl_ty(db) {
            Some(ty) => match ty.base_ty(db).data(db) {
                TyData::TyBase(base) => Some(*base),
                _ => continue,
            },
            None if impl_.ty(db).has_pending(db) => None,
            None => continue,
        };
        for c in impl_.hir_consts(db) {
            if let Some(name) = c.name.to_opt() {
                map.entry((base, name)).or_default().push(impl_);
            }
        }
    }
    map
}

fn reject_generic_args<'db>(
    db: &'db dyn HirAnalysisDb,
    path: PathId<'db>,
) -> Result<(), PathResError<'db>> {
    let args = path.generic_args(db);
    if !args.is_empty(db) {
        return Err(PathResError::new(
            PathResErrorKind::ArgNumMismatch {
                expected: 0,
                given: args.data(db).len(),
            },
            path,
        ));
    }
    Ok(())
}

/// Searches inherent `impl` blocks of the receiver type for an associated
/// const named `name`. Returns the first impl whose self type unifies with the
/// receiver and whose `where` constraints hold for it.
///
/// Two inherent impls that define the same const for the same type are a
/// definition-site conflict (see [`earliest_conflicting_inherent_const_impl`]),
/// exactly like conflicting inherent methods, so here we simply pick the first
/// applicable impl; a conflicting program is already rejected at its
/// definition.
fn select_inherent_const_candidate<'db>(
    db: &'db dyn HirAnalysisDb,
    receiver_ty: TyId<'db>,
    name: IdentId<'db>,
    scope: ScopeId<'db>,
    assumptions: PredicateListId<'db>,
    lowering_cx: &LoweringContext<'db>,
) -> Result<Option<Impl<'db>>, PathResErrorKind<'db>> {
    // Inherent impls can only be probed for concrete receiver types.
    let TyData::TyBase(receiver_base) = receiver_ty.base_ty(db).data(db) else {
        return Ok(None);
    };

    // Search the call-site ingot, its resolved dependencies, and the receiver
    // type's own ingot. Dependencies matter for primitives: `receiver_ty.ingot`
    // is `None` for `u256` etc., yet core/std may define `impl u256 { const X }`,
    // so a downstream `u256::X` must look into those dependency ingots. This
    // mirrors how the inherent-method table merges external ingots.
    let scope_view = scope.ingot_view(db);
    // `IndexSet` dedupes while preserving the deliberate search order
    // (call-site ingot, then dependencies, then the receiver's own ingot).
    let mut search_views: IndexSet<crate::hir_def::IngotView<'db>> = IndexSet::default();
    search_views.insert(scope_view);
    for (_, external) in scope_view.resolved_external_ingots_at(db) {
        search_views.insert(*external);
    }
    if let Some(recv_view) = receiver_ty.ingot_view(db) {
        search_views.insert(recv_view);
    }

    // Most names have no inherent candidate. Only canonicalize on a hit.
    let canonical_receiver =
        std::cell::LazyCell::new(|| Canonicalized::new(db, receiver_ty).canonical());
    for &view in &search_views {
        let Some(impls) = ingot_impl_const_map(db, view).get(&(Some(*receiver_base), name)) else {
            continue;
        };
        let solve_cx =
            TraitSolveCx::new(db, view.root_mod_at(db).scope()).with_assumptions(assumptions);
        for &impl_ in impls {
            let (impl_ty, impl_obs) = impl_.admissible_inherent_impl_ty_with_observations(db);
            lowering_cx.record_observations(db, impl_obs);
            let Some(impl_ty) = impl_ty else {
                continue;
            };

            let mut table = UnificationTable::new(db);
            let receiver = canonical_receiver.extract_identity(&mut table);
            let receiver = table.instantiate_to_term(receiver);

            // Instantiate the impl's params once so the target type and the
            // impl's `where` constraints share the same inference vars.
            let impl_params = collect_generic_params(db, impl_.into()).params(db);
            let fresh_args = table.instantiate_with_fresh_vars(impl_params.to_vec());
            let impl_ty = Binder::bind(impl_.into(), impl_ty).instantiate(db, &fresh_args);
            let impl_ty = table.instantiate_to_term(impl_ty);
            let unify_res = table.unify(impl_ty, receiver);
            lowering_cx.record_observations(db, table.take_observations());
            if unify_res.is_err() {
                continue;
            }

            // Conditional inherent impls (`impl<T> Foo<T> where T: Default`)
            // only provide the const when their constraints hold for the
            // receiver. Keep a pending candidate visible so type checking
            // and evaluation can defer on its instantiated bounds.
            lowering_cx.record_observations(
                db,
                crate::analysis::ty::trait_resolution::constraint::decl_bounds_observations(
                    db,
                    impl_.into(),
                ),
            );
            let constraints = collect_constraints(db, impl_.into())
                .instantiate(db, &fresh_args)
                .fold_with(db, &mut table);
            let satisfied = constraints.list(db).iter().all(|&constraint| {
                let (sat, obs) =
                    crate::analysis::ty::trait_resolution::is_goal_satisfiable_with_evidence(
                        db, solve_cx, constraint,
                    );
                lowering_cx.record_observations(db, obs);
                matches!(
                    sat,
                    GoalSatisfiability::Satisfied(_)
                        | GoalSatisfiability::PendingDependency(_)
                        | GoalSatisfiability::ContainsInvalid
                )
            });
            if satisfied {
                return Ok(Some(impl_));
            }
        }
    }

    // A pending target can displace a trait constant. A second matching
    // inherent definition would instead be a definition-site conflict.
    for view in search_views {
        if view.stage(db) == common::ingot::Stage::InterfaceInput
            && let Some(pending) = ingot_impl_const_map(db, view).get(&(None, name))
            && pending.iter().any(|&item| {
                let (ty, ty_obs) = item.ty_with_observations(db);
                let (matched, obs) = pending_impl_match(
                    db,
                    PendingReceiver::Term(*canonical_receiver),
                    scope,
                    assumptions,
                    ty,
                    ty_obs,
                    item.into(),
                );
                lowering_cx.record_observations(db, obs);
                matched.is_some()
            })
        {
            return Err(PathResErrorKind::PendingMember(PendingReason::AuthoredImpl));
        }
    }

    Ok(None)
}

/// Definition-site conflict detection for inherent associated consts: finds the
/// earliest other inherent impl that defines a const named `name` for the same
/// type, so an unreferenced conflict is still diagnosed.
///
/// Conflict is purely structural (the impls' self types unify), exactly like
/// the inherent-method conflict check. Two impls of the same type defining the
/// same const collide regardless of their `where` clauses.
pub(crate) fn earliest_conflicting_inherent_const_impl<'db>(
    db: &'db dyn HirAnalysisDb,
    impl_: Impl<'db>,
    name: IdentId<'db>,
) -> Option<Impl<'db>> {
    let self_ty = impl_.admissible_inherent_impl_ty(db)?;
    let TyData::TyBase(base) = self_ty.base_ty(db).data(db) else {
        return None;
    };
    let own_view = impl_.top_mod(db).ingot_view(db);

    // Search dependency ingots before the impl's own ingot, mirroring
    // `select_inherent_const_candidate`. This matters for primitives: core and
    // std are both allowed to `impl u256`, so a duplicate const across that
    // dependency edge must be detected. Dependencies come first so the conflict
    // is reported once, anchored at the dependency's definition.
    let mut search_views: IndexSet<crate::hir_def::IngotView<'db>> = IndexSet::default();
    for (_, ext) in own_view.resolved_external_ingots_at(db) {
        search_views.insert(*ext);
    }
    search_views.insert(own_view);

    // `ingot_impl_const_map` lists an impl once per matching const, so dedupe
    // while preserving the stable order used for anchoring.
    let mut ordered: IndexSet<Impl<'db>> = IndexSet::default();
    for view in search_views {
        if let Some(cands) = ingot_impl_const_map(db, view).get(&(Some(*base), name)) {
            ordered.extend(cands.iter().copied());
        }
    }
    let self_idx = ordered.get_index_of(&impl_)?;

    // Only report against an *earlier* impl so each conflicting pair yields a
    // single diagnostic, anchored at the first definition.
    ordered
        .iter()
        .take(self_idx)
        .copied()
        .find(|&other| inherent_impl_self_types_unify(db, impl_, other))
}

/// Finds an inherent associated function that an inherent const named `name`
/// would shadow: path resolution resolves the const before method selection,
/// so the function becomes unreachable. Returns the function's name span for a
/// definition-site diagnostic.
pub(crate) fn shadowed_inherent_fn_for_const<'db>(
    db: &'db dyn HirAnalysisDb,
    impl_: Impl<'db>,
    name: IdentId<'db>,
) -> Option<DynLazySpan<'db>> {
    let self_ty = impl_.admissible_inherent_impl_ty(db)?;
    let view = impl_.top_mod(db).ingot_view(db);
    for cand in probe_method(
        db,
        view,
        MethodProbe {
            receiver: self_ty,
            assumptions: collect_constraints(db, impl_.into()).instantiate_identity(),
        },
        impl_.scope(),
        name,
    ) {
        let CallableDef::Func(func) = cand.def else {
            continue;
        };
        let Some(ItemKind::Impl(fn_impl)) = func.scope().parent_item(db) else {
            continue;
        };
        if fn_impl == impl_ || inherent_impl_self_types_unify(db, impl_, fn_impl) {
            return Some(cand.def.name_span());
        }
    }
    None
}

/// `true` if the two inherent impls' self types unify (with each impl's params
/// instantiated as fresh inference vars). This is the structural conflict
/// notion used for inherent methods, applied to consts.
fn inherent_impl_self_types_unify<'db>(
    db: &'db dyn HirAnalysisDb,
    a: Impl<'db>,
    b: Impl<'db>,
) -> bool {
    let (Some(a_ty), Some(b_ty)) = (
        a.admissible_inherent_impl_ty(db),
        b.admissible_inherent_impl_ty(db),
    ) else {
        return false;
    };
    let mut table = UnificationTable::new(db);
    let instantiate = |table: &mut UnificationTable<'db>, impl_: Impl<'db>, ty: TyId<'db>| {
        let args = table.instantiate_with_fresh_vars(
            collect_generic_params(db, impl_.into()).params(db).to_vec(),
        );
        let self_ty = Binder::bind(impl_.into(), ty).instantiate(db, &args);
        table.instantiate_to_term(self_ty)
    };
    let a_self = instantiate(&mut table, a, a_ty);
    let b_self = instantiate(&mut table, b, b_ty);
    table.unify(a_self, b_self).is_ok()
}

fn assoc_ty_owner_holds_by_assumption<'db>(
    db: &'db dyn HirAnalysisDb,
    scope: ScopeId<'db>,
    assumptions: PredicateListId<'db>,
    assoc_ty: &AssocTy<'db>,
    lowering_cx: &LoweringContext<'db>,
) -> Option<PredicateListId<'db>> {
    let mut solve_assumptions = assumptions;
    let mut item = Some(scope.item());
    while let Some(current) = item {
        if let ItemKind::Trait(trait_) = current {
            let pred = trait_self_predicate(db, trait_);
            solve_assumptions = solve_assumptions.merge(db, PredicateListId::new(db, vec![pred]));
            break;
        }
        item = current.scope().parent_item(db);
    }
    let solve_cx = TraitSolveCx::new(db, scope).with_assumptions(solve_assumptions);
    let (selection, sel_obs) = resolve_trait_impl_instance_with_observations(
        db,
        solve_cx,
        assoc_ty.trait_.as_predicate(db),
    );
    lowering_cx.record_observations(db, sel_obs);
    matches!(
        selection,
        Selection::Unique(resolved)
            if matches!(resolved.selected().origin(db), ImplementorOrigin::Assumption)
    )
    .then(|| {
        let (extended, ext_obs) = solve_assumptions.extend_all_bounds_with_observations(db);
        lowering_cx.record_observations(db, ext_obs);
        extended
    })
}

fn select_assoc_const_candidate<'db>(
    db: &'db dyn HirAnalysisDb,
    receiver_ty: TyId<'db>,
    name: IdentId<'db>,
    scope: ScopeId<'db>,
    assumptions: PredicateListId<'db>,
    lowering_cx: &LoweringContext<'db>,
) -> AssocConstSelection<'db> {
    // Qualified type: `<A as T>::C` must resolve against the explicit trait instance.
    if let TyData::QualifiedTy(trait_inst) = receiver_ty.data(db) {
        return if trait_inst.def(db).const_(db, name).is_some() {
            AssocConstSelection::Found(*trait_inst)
        } else {
            AssocConstSelection::NotFound
        };
    }

    // When the receiver is a type parameter (or otherwise projection-like),
    // we don't know its concrete type yet, so probing impls would pull in many
    // unrelated candidates and frequently lead to spurious ambiguity.
    //
    // In that case, rely on in-scope bounds (`assumptions`) to provide
    // candidates. The list is elaborated so constants inherited through
    // transitive super-trait bounds are visible.
    let (base_ty, _) = receiver_ty.decompose_ty_app(db);
    let base = base_ty.data(db);
    let bounds_only = matches!(
        base,
        TyData::TyParam(_) | TyData::AssocTy(_) | TyData::QualifiedTy(_)
    );
    if bounds_only || matches!(base, TyData::TypeEval(_)) {
        let (assumptions, ext_obs) = assumptions.extend_all_bounds_with_observations(db);
        lowering_cx.record_observations(db, ext_obs);
        let mut matches: IndexSet<TraitInstId<'db>> = IndexSet::default();
        let receiver = Canonicalized::new(db, receiver_ty);
        let (_, scratch_obs) = receiver.with_materialized_with_observations(db, |cx| {
            let match_bound = |cx: &mut MaterializedCx<'_, 'db, TyId<'db>>,
                               normalized: Option<TyId<'db>>,
                               pred: TraitInstId<'db>| {
                let snapshot = cx.snapshot();
                let receiver = match normalized {
                    Some(ty) => cx.materialize(ty),
                    None => cx.query(),
                };
                // A `*`-kinded receiver needs a fully applied bound `Self`; a
                // container-kinded one is compared as the bound states it.
                let self_ty = if receiver.is_star_kind(db) {
                    cx.materialize_to_term(pred.self_ty(db))
                } else {
                    cx.materialize(pred.self_ty(db))
                };

                let pred = cx.materialize(pred);
                let candidate = if cx.unify::<TyId<'db>>(receiver, self_ty).is_ok()
                    && let Some(pred) = cx.try_extract::<TraitInstId<'db>>(pred)
                    && pred.def(db).const_(db, name).is_some()
                {
                    // Constants inherited through super-trait bounds are
                    // covered by the elaborated assumption list.
                    let (normalized, norm_obs) =
                        normalize_from_assumptions_with_observations(db, pred, scope, assumptions);
                    lowering_cx.record_observations(db, norm_obs);
                    Some(normalized)
                } else {
                    None
                };

                cx.rollback_to(snapshot);
                candidate
            };
            matches.extend(
                assumptions
                    .list(db)
                    .iter()
                    .filter_map(|&pred| match_bound(cx, None, pred)),
            );

            // Applied projections must match the full receiver, just like explicit bounds.
            let recover = |cx: &mut MaterializedCx<'_, 'db, TyId<'db>>, bound, evidence| {
                if receiver_ty == base_ty {
                    Some(bound)
                } else {
                    let (normalized, norm_obs) = normalize_from_assumptions_with_observations(
                        db,
                        receiver_ty,
                        scope,
                        evidence,
                    );
                    lowering_cx.record_observations(db, norm_obs);
                    match_bound(cx, Some(normalized), bound)
                }
            };
            if let TyData::AssocTy(assoc_ty) = base_ty.data(db) {
                let trait_ = assoc_ty.trait_.def(db);
                let assoc_name = assoc_ty.name;
                if let Some(decl) = trait_.assoc_ty(db, assoc_name) {
                    let formal_trait =
                        TraitInstId::new_simple(db, trait_, trait_.params(db).to_vec());
                    let formal_assoc_ty =
                        cx.materialize(TyId::assoc_ty(db, formal_trait.trait_ref(db), assoc_name));
                    let formal_self = cx.materialize(formal_trait.self_ty(db));
                    let decl_scope = trait_.scope();
                    let decl_assumptions =
                        collect_constraints(db, trait_.into()).instantiate_identity();
                    for bound in &decl.bounds {
                        if let TypeBound::Trait(trait_ref, _) = *bound
                            && let Ok(inst) = cx.lower_trait_ref(
                                formal_assoc_ty,
                                trait_ref,
                                decl_scope,
                                decl_assumptions,
                                Some(formal_self),
                            )
                            && let Some(inst) = cx.try_extract::<TraitInstId<'db>>(inst)
                        {
                            let inst = Binder::bind(trait_.into(), inst)
                                .instantiate(db, assoc_ty.trait_.args(db));
                            let (supertraits, sup_obs) = PredicateListId::new(db, vec![inst])
                                .extend_supertraits_only_with_observations(db);
                            lowering_cx.record_observations(db, sup_obs);
                            for &bound_inst in supertraits.list(db) {
                                let (bound_inst, norm_obs) =
                                    normalize_from_assumptions_with_observations(
                                        db,
                                        bound_inst,
                                        scope,
                                        assumptions,
                                    );
                                lowering_cx.record_observations(db, norm_obs);
                                if bound_inst.def(db).const_(db, name).is_some() {
                                    matches.extend(recover(cx, bound_inst, assumptions));
                                }
                            }
                        }
                    }
                    if let Some(norm_assumptions) = assoc_ty_owner_holds_by_assumption(
                        db,
                        scope,
                        assumptions,
                        assoc_ty,
                        lowering_cx,
                    ) {
                        let (normalized_base, norm_obs) =
                            normalize_from_assumptions_with_observations(
                                db,
                                base_ty,
                                scope,
                                norm_assumptions,
                            );
                        lowering_cx.record_observations(db, norm_obs);
                        let (implied_bounds, imp_obs) =
                            assoc_type_implied_supertrait_bounds_with_observations(
                                db, trait_, assoc_name,
                            );
                        lowering_cx.record_observations(db, imp_obs);
                        for &bound in implied_bounds.list(db) {
                            let bound_inst = Binder::bind(trait_.into(), bound)
                                .instantiate(db, assoc_ty.trait_.args(db));
                            let (bound_inst, norm_obs) =
                                normalize_from_assumptions_with_observations(
                                    db,
                                    bound_inst,
                                    scope,
                                    norm_assumptions,
                                );
                            lowering_cx.record_observations(db, norm_obs);
                            if bound_inst.self_ty(db) == normalized_base
                                && bound_inst.def(db).const_(db, name).is_some()
                            {
                                matches.extend(recover(cx, bound_inst, norm_assumptions));
                            }
                        }
                    }
                }
            }
        });
        lowering_cx.record_observations(db, scratch_obs);

        // A neutral computation can still match a blanket impl.
        if bounds_only || !matches.is_empty() {
            return match matches.len() {
                0 => AssocConstSelection::NotFound,
                1 => AssocConstSelection::Found(*matches.iter().next().unwrap()),
                _ => AssocConstSelection::Ambiguous(matches.into_iter().collect()),
            };
        }
    }

    let receiver = Canonicalized::new(db, receiver_ty);
    let mut pending = Vec::new();
    let lookup = AssocLookup {
        scope,
        assumptions,
        receiver: &receiver,
        lowering_cx,
    };
    let mut matches: IndexSet<TraitInstId<'db>> = IndexSet::default();
    // Candidates whose trait arguments this receiver doesn't determine.
    let mut unresolved: IndexSet<TraitInstId<'db>> = IndexSet::default();
    let mut enclosing: IndexSet<TraitInstId<'db>> = IndexSet::default();
    let (_, scratch_obs) = receiver.with_materialized_with_observations(db, |cx| {
        let receiver_ty = cx.query();
        for view in lookup.views(db) {
            let (candidates, sel_obs) = impls_for_ty_with_satisfied_constraints_with_observations(
                db,
                view,
                receiver.canonical(),
                assumptions,
                |def| AssocMember::Const(name).declared_by(db, def),
                || {},
                |candidate, exact| pending.push((candidate, exact)),
            );
            lowering_cx.record_observations(db, sel_obs);
            for candidate in candidates {
                let declared = candidate.trait_(db);
                // Candidate discovery proves applicability but returns the impl's
                // binder. Recover its arguments from this receiver before the
                // selected trait instance leaves the inference context.
                let snapshot = cx.snapshot();
                let inst = cx.instantiate_with_fresh_vars(declared);
                if cx.unify::<TyId<'db>>(receiver_ty, inst.self_ty(db)).is_ok() {
                    let inst = cx.try_extract::<TraitInstId<'db>>(inst).unwrap_or_else(|| {
                        unresolved.insert(declared);
                        declared
                    });
                    matches.insert(inst);
                    if is_enclosing_impl(db, candidate, scope) {
                        enclosing.insert(inst);
                    }
                }
                cx.rollback_to(snapshot);
            }
        }
    });
    lowering_cx.record_observations(db, scratch_obs);

    let candidates = match lookup.visible_candidates(
        db,
        AssocMember::Const(name),
        &enclosing,
        &pending,
        matches.into_iter().collect(),
        |inst| *inst,
    ) {
        Ok(candidates) => candidates,
        Err(reason) => return AssocConstSelection::Pending(reason),
    };
    // A candidate whose trait arguments are unknown can't be selected.
    match candidates.first() {
        None => AssocConstSelection::NotFound,
        Some(&inst) if candidates.len() == 1 && !unresolved.contains(&inst) => {
            AssocConstSelection::Found(inst)
        }
        Some(_) => AssocConstSelection::Ambiguous(candidates.into_iter().collect()),
    }
}

#[derive(Clone, Copy)]
enum AssocMember<'db> {
    Const(IdentId<'db>),
    Type(IdentId<'db>),
}

impl<'db> AssocMember<'db> {
    fn declared_by(self, db: &'db dyn HirAnalysisDb, def: Trait<'db>) -> bool {
        match self {
            Self::Const(name) => def.const_(db, name).is_some(),
            Self::Type(name) => def.assoc_ty(db, name).is_some(),
        }
    }
}

/// Concrete associated types and constants have the same lookup scope.
/// A qualified path or an explicit bound already determines the trait.
struct AssocLookup<'a, 'db> {
    scope: ScopeId<'db>,
    assumptions: PredicateListId<'db>,
    receiver: &'a Canonicalized<'db, TyId<'db>>,
    lowering_cx: &'a LoweringContext<'db>,
}

impl<'db> AssocLookup<'_, 'db> {
    fn views(
        &self,
        db: &'db dyn HirAnalysisDb,
    ) -> impl Iterator<Item = crate::hir_def::IngotView<'db>> {
        let scope = self.scope.ingot_view(db);
        std::iter::once(scope).chain(
            self.receiver
                .original()
                .ingot_view(db)
                .filter(|&view| view != scope),
        )
    }

    /// Among multiple candidates prefer those in scope or in the enclosing
    /// impl. A second provider can remove the exemption from imports for
    /// a sole out-of-scope provider.
    fn visible_candidates<T>(
        &self,
        db: &'db dyn HirAnalysisDb,
        member: AssocMember<'db>,
        enclosing: &IndexSet<TraitInstId<'db>>,
        pending: &[(ImplementorId<'db>, Option<TraitInstId<'db>>)],
        candidates: Vec<T>,
        inst: impl Fn(&T) -> TraitInstId<'db>,
    ) -> Result<Vec<T>, PendingReason> {
        let available = std::cell::LazyCell::new(|| {
            traits_available_for_selection(db, self.scope, self.assumptions.implied_trait_defs(db))
        });
        let visible = |candidate: &T| {
            let inst = inst(candidate);
            enclosing.contains(&inst) || available.contains(&inst.def(db))
        };
        if !candidates.is_empty() && trait_visibility_is_pending(db, self.scope, || &available) {
            return Err(PendingReason::GeneratedModule);
        }

        let has_visible = std::cell::LazyCell::new(|| candidates.iter().any(&visible));
        let proven = match candidates.as_slice() {
            [only] => Some(inst(only)),
            _ => None,
        };
        for &(candidate, exact) in pending {
            if exact.is_some_and(|exact| candidates.iter().any(|c| inst(c) == exact)) {
                continue;
            }
            if !*has_visible
                || available.contains(&candidate.trait_def(db))
                || is_enclosing_impl(db, candidate, self.scope)
            {
                return Err(PendingReason::AuthoredImpl);
            }
        }
        for view in self.views(db) {
            if view.stage(db) != common::ingot::Stage::InterfaceInput {
                continue;
            }
            let env = crate::analysis::ty::trait_def::ingot_trait_env(db, view);
            for &item in &env.pending_trait_impls {
                // An empty impl can inherit the only associated type or constant
                // from its trait. Even a call can select a callable constant
                // before a method of the same name.
                let (ty, ty_obs) = item.ty_with_observations(db);
                let (matched, obs) = pending_impl_match(
                    db,
                    PendingReceiver::AsWritten(self.receiver.canonical()),
                    self.scope,
                    self.assumptions,
                    ty,
                    ty_obs,
                    item.into(),
                );
                self.lowering_cx.record_observations(db, obs);
                let Some(matched) = matched else {
                    continue;
                };
                if !*has_visible
                    || self.scope.is_transitive_child_of(db, item.scope())
                    || available.iter().any(|&def| {
                        if !member.declared_by(db, def) {
                            return false;
                        }
                        let (competes, obs) = pending_trait_can_compete_with_observations(
                            db,
                            item,
                            def,
                            self.receiver.original(),
                            proven,
                            &matched,
                        );
                        self.lowering_cx.record_observations(db, obs);
                        competes
                    })
                {
                    return Err(PendingReason::PendingTraitPath);
                }
            }
        }
        Ok(visible_candidates(candidates, || visible).unwrap_or_else(|all| all))
    }
}
/// Whether `implementor` is the trait impl that `scope` is in. Its items are
/// selected by paths such as `Self::SIZE` in it although its trait needn't be
/// in scope, as in `impl api::Local for u8`.
fn is_enclosing_impl<'db>(
    db: &'db dyn HirAnalysisDb,
    implementor: ImplementorId<'db>,
    scope: ScopeId<'db>,
) -> bool {
    matches!(implementor.origin(db), ImplementorOrigin::Hir(impl_trait)
        if scope.is_transitive_child_of(db, impl_trait.scope()))
}

/// The bounds implied by a trait's own `Self: Trait` predicate.
///
/// Header positions such as a trait method signature deliberately withhold the
/// self-predicate from `assumptions`, because assuming it while the trait's
/// interface is still being lowered can recurse through the in-progress
/// definition (see `header_constraints_for`). Its implied bounds are still
/// sound for naming and comparing associated types, which never discharges a
/// goal, so they are reconstructed locally where they are needed.
fn trait_self_implied_bounds<'db>(
    db: &'db dyn HirAnalysisDb,
    trait_: Trait<'db>,
    lowering_cx: &LoweringContext<'db>,
) -> PredicateListId<'db> {
    let (extended, ext_obs) = PredicateListId::new(db, vec![trait_self_predicate(db, trait_)])
        .extend_all_bounds_with_observations(db);
    lowering_cx.record_observations(db, ext_obs);
    extended
}

/// Evidence for comparing associated-type candidates with each other: the
/// caller's assumptions and everything they imply, plus the enclosing trait's
/// implied bounds when the receiver is that trait's `Self`.
///
/// Without the implied bounds a supertrait equality such as
/// `Left: Base<Item = u256>` is invisible while normalizing, so a binding-free
/// projection reached through a second supertrait cannot be recognized as the
/// same type, and two paths to one declaration are reported as an ambiguity.
fn assoc_ty_candidate_evidence<'db>(
    db: &'db dyn HirAnalysisDb,
    ty: TyId<'db>,
    assumptions: PredicateListId<'db>,
    lowering_cx: &LoweringContext<'db>,
) -> PredicateListId<'db> {
    let (evidence, ext_obs) = assumptions.extend_all_bounds_with_observations(db);
    lowering_cx.record_observations(db, ext_obs);
    if let TyData::TyParam(param) = ty.data(db)
        && param.is_trait_self()
        && let Some(trait_) = param.owner.resolve_to::<Trait>(db)
    {
        let mut list = evidence.list(db).to_vec();
        for &bound in trait_self_implied_bounds(db, trait_, lowering_cx).list(db) {
            if !list.contains(&bound) {
                list.push(bound);
            }
        }
        return PredicateListId::new(db, list);
    }
    evidence
}

/// What `path`'s generic arguments, a mode among them, make of `assoc`, the
/// associated type or shape it names: a shape at the mode its last segment
/// gives it alone, `D::Step<ref>`. A type takes no mode (3-0083), and a
/// shape takes `ref` or `mut` alone. `None` for a path without a mode
/// argument.
fn assoc_at_mode_arg<'db>(
    db: &'db dyn HirAnalysisDb,
    assoc: TyId<'db>,
    path: PathId<'db>,
    mut report: impl FnMut(usize, &InvalidCause<'db>),
) -> Option<Result<TyId<'db>, PathResError<'db>>> {
    let args = path.generic_args(db).data(db);
    let index = args
        .iter()
        .position(|arg| matches!(arg, GenericArg::Mode(_)))?;
    let is_shape = matches!(assoc.data(db), TyData::AssocTy(projection) if projection.is_shape(db));
    Some(match args.as_slice() {
        [GenericArg::Mode(TypeMode::Ref)] if is_shape => {
            Ok(assoc.with_shape_mode(db, ShapeMode::Ref))
        }
        [GenericArg::Mode(TypeMode::Mut)] if is_shape => {
            Ok(assoc.with_shape_mode(db, ShapeMode::Mut))
        }
        [_, _, ..] if is_shape => Err(PathResError::new(
            PathResErrorKind::ArgNumMismatch {
                expected: 1,
                given: args.len(),
            },
            path,
        )),
        _ => {
            let cause = InvalidCause::ModeArgNotShape;
            report(index, &cause);
            Ok(TyId::invalid(db, cause))
        }
    })
}

fn find_associated_type_in_mode<'db>(
    db: &'db dyn HirAnalysisDb,
    scope: ScopeId<'db>,
    ty: Canonicalized<'db, TyId<'db>>,
    name: IdentId<'db>,
    assumptions: PredicateListId<'db>,
    lowering_cx: &LoweringContext<'db>,
    report_blocked: impl Fn(),
) -> Result<SmallVec<(TraitInstId<'db>, TyId<'db>), 4>, FindAssociatedTypeError> {
    let const_bodies = lowering_cx.const_bodies();
    let canonical_ty = ty.canonical();
    let original_ty = ty.original();

    // Candidate discovery must see implied bounds: `T: Sub` with
    // `trait Sub: Super { .. }` makes `Super`'s associated types reachable
    // through `T::Item`.
    let (assumptions, ext_obs) = assumptions.extend_all_bounds_with_observations(db);
    lowering_cx.record_observations(db, ext_obs);

    // Qualified type: `<A as T>::B`. Always construct the associated type projection
    // against the qualified trait instance; bindings (if any) will be handled downstream.
    if let TyData::QualifiedTy(trait_inst) = original_ty.data(db) {
        return Ok(trait_inst
            .project_assoc_ty(db, name)
            .map_or_else(SmallVec::new, |projection| {
                smallvec![(*trait_inst, projection)]
            }));
    }

    let mut candidates = SmallVec::new();
    let mut enclosing: IndexSet<TraitInstId<'db>> = IndexSet::default();

    if let TyData::TyParam(param) = original_ty.data(db) {
        // Trait self, in trait or impl trait. Associated type must be in this trait
        // or, inside a trait, in one of its supertraits.
        if param.is_trait_self() {
            if let Some(trait_) = param.owner.resolve_to::<Trait>(db) {
                let trait_inst = trait_self_predicate(db, trait_);
                if trait_.assoc_ty(db, name).is_some() {
                    let assoc_ty = TyId::assoc_ty(db, trait_inst.trait_ref(db), name);
                    return Ok(smallvec![(trait_inst, assoc_ty)]);
                }

                // The trait's `Self` also satisfies the trait's declared supertraits,
                // so their associated types are reachable as `Self::Name` too. Bounds
                // on the trait's own associated types have another self type and are
                // skipped. In a header position such as a trait method signature
                // `assumptions` does not carry the enclosing trait's own `Self`
                // bounds, so these are merged with the contextual candidates
                // collected below rather than returned here: a method-level
                // `where Self: Extra` is an equally valid source and must
                // participate in ambiguity resolution.
                for &bound in trait_self_implied_bounds(db, trait_, lowering_cx).list(db) {
                    if bound.def(db) != trait_
                        && bound.self_ty(db) == original_ty
                        && let Some(assoc_ty) = bound.project_assoc_ty(db, name)
                    {
                        candidates.push((bound, assoc_ty));
                    }
                }
            } else if let Some(impl_trait) = param.owner.resolve_to::<ImplTrait>(db) {
                let (trait_res, obs) = impl_trait.trait_inst_result_with_observations(db);
                lowering_cx.record_observations(db, obs);
                if let Ok(trait_inst) = trait_res
                    && let Some(assoc_ty) = trait_inst.project_assoc_ty(db, name)
                {
                    return Ok(smallvec![(trait_inst, assoc_ty)]);
                }
            }
        }
    }

    let mut pending = Vec::new();
    let lookup = AssocLookup {
        scope,
        assumptions,
        receiver: &ty,
        lowering_cx,
    };
    let is_param = matches!(original_ty.data(db), TyData::TyParam(_));
    let is_computed = matches!(original_ty.base_ty(db).data(db), TyData::TypeEval(_));
    let mut search_impls = !is_param;

    let (res, scratch_obs) =
        ty.with_materialized_with_observations(db, |cx| -> Result<(), FindAssociatedTypeError> {
            let lhs_ty = cx.query();

            // Parameters and neutral computations use explicit bounds. Concrete
            // receivers get their candidates from impl lookup to avoid spurious
            // ambiguity between bounds and implementations. The parameters in
            // these bounds are the ones in scope, so they are matched as they
            // are: freshening them would let a bound on `T` match `U` or `Self`.
            if is_param || is_computed {
                for &trait_inst in assumptions.list(db) {
                    let snapshot = cx.snapshot();
                    let pred_self_ty = cx.materialize(trait_inst.self_ty(db));

                    if cx.unify::<TyId<'db>>(lhs_ty, pred_self_ty).is_ok() {
                        let trait_inst = cx.materialize(trait_inst);
                        if let Some(assoc_ty) = trait_inst.project_assoc_ty(db, name)
                            && let (Some(inst), Some(assoc_ty)) = (
                                cx.try_extract::<TraitInstId<'db>>(trait_inst),
                                cx.try_extract::<TyId<'db>>(assoc_ty),
                            )
                        {
                            candidates.push((inst, assoc_ty));
                        }
                    }
                    cx.rollback_to(snapshot);
                }
                // Prefer matching bounds over blanket impls for neutral computations.
                search_impls = is_computed && candidates.is_empty();
            }

            // Search both the call-site ingot and the receiver's ingot so local
            // traits on external types and external traits on local types are both visible.
            if search_impls {
                for view in lookup.views(db) {
                    let (impls, sel_obs) =
                        impls_for_ty_with_satisfied_constraints_with_observations(
                            db,
                            view,
                            canonical_ty,
                            assumptions,
                            |def| AssocMember::Type(name).declared_by(db, def),
                            &report_blocked,
                            |candidate, exact| pending.push((candidate, exact)),
                        );
                    lowering_cx.record_observations(db, sel_obs);
                    for impl_ in impls {
                        let impl_ = match const_bodies {
                            ConstBodyLowering::Eager => {
                                let (impl_, assoc_obs) =
                                    complete_impl_assoc_ty_with_observations(db, impl_, name);
                                lowering_cx.record_observations(db, assoc_obs);
                                let Some(impl_) = impl_ else {
                                    continue;
                                };
                                impl_
                            }
                            ConstBodyLowering::Deferred => {
                                let (impl_, assoc_obs) =
                                    complete_candidate_impl_assoc_ty_with_observations(
                                        db, impl_, name,
                                    );
                                lowering_cx.record_observations(db, assoc_obs);
                                let Some(impl_) = impl_ else {
                                    continue;
                                };
                                impl_
                            }
                        };
                        if let Some(Some((inst, assoc_ty))) =
                            cx.with_impl_assoc_ty(impl_, lhs_ty, name, |cx, inst, assoc_ty| {
                                Some((
                                    cx.try_extract::<TraitInstId<'db>>(inst)?,
                                    cx.try_extract::<TyId<'db>>(assoc_ty)?,
                                ))
                            })
                        {
                            candidates.push((inst, assoc_ty));
                            if is_enclosing_impl(db, impl_, scope) {
                                enclosing.insert(inst);
                            }
                        }
                    }
                }
            }

            // Projections such as `T::Assoc::Item` can be resolved either from an
            // explicit bound on `T::Assoc` or from the bounds declared on the
            // associated type itself.
            if let TyData::AssocTy(assoc_ty) = original_ty.data(db) {
                for &trait_inst in assumptions.list(db) {
                    let snapshot = cx.snapshot();
                    let trait_inst = cx.materialize(trait_inst);
                    if cx
                        .unify::<TyId<'db>>(lhs_ty, trait_inst.self_ty(db))
                        .is_ok()
                        && let Some(inst) = cx.try_extract::<TraitInstId<'db>>(trait_inst)
                    {
                        let (inst, norm_obs) = normalize_from_assumptions_with_observations(
                            db,
                            inst,
                            scope,
                            assumptions,
                        );
                        lowering_cx.record_observations(db, norm_obs);
                        if let Some(assoc_ty) = inst.project_assoc_ty(db, name) {
                            candidates.push((inst, assoc_ty));
                        }
                    }
                    cx.rollback_to(snapshot);
                }

                let trait_ = assoc_ty.trait_.def(db);
                let assoc_name = assoc_ty.name;
                if let Some(decl) = trait_.assoc_ty(db, assoc_name) {
                    // Lower bounds in the owner trait's declaration scope so
                    // generic parameters like `X` in `type Out: Derived<X>` bind
                    // to the trait's parameters rather than caller parameters of
                    // the same name, then instantiate with `assoc_ty.trait_.args`.
                    let formal_trait =
                        TraitInstId::new_simple(db, trait_, trait_.params(db).to_vec());
                    let formal_assoc_ty =
                        cx.materialize(TyId::assoc_ty(db, formal_trait.trait_ref(db), assoc_name));
                    let formal_self = cx.materialize(formal_trait.self_ty(db));
                    let decl_scope = trait_.scope();
                    let decl_assumptions =
                        collect_constraints(db, trait_.into()).instantiate_identity();
                    for bound in &decl.bounds {
                        let TypeBound::Trait(trait_ref, _) = *bound else {
                            continue;
                        };

                        let inst = match cx.lower_trait_ref(
                            formal_assoc_ty,
                            trait_ref,
                            decl_scope,
                            decl_assumptions,
                            Some(formal_self),
                        ) {
                            Ok(inst) => inst,
                            Err(TraitRefLowerError::Cycle) => {
                                return Err(FindAssociatedTypeError::InfiniteBoundRecursion);
                            }
                            Err(TraitRefLowerError::PathResError(err))
                                if err.is_infinite_bound_recursion() =>
                            {
                                return Err(FindAssociatedTypeError::InfiniteBoundRecursion);
                            }
                            Err(_) => continue,
                        };

                        if let Some(inst) = cx.try_extract::<TraitInstId<'db>>(inst) {
                            let inst = Binder::bind(trait_.into(), inst)
                                .instantiate(db, assoc_ty.trait_.args(db));
                            let (supertraits, sup_obs) = PredicateListId::new(db, vec![inst])
                                .extend_supertraits_only_with_observations(db);
                            lowering_cx.record_observations(db, sup_obs);
                            for &bound_inst in supertraits.list(db) {
                                let (bound_inst, norm_obs) =
                                    normalize_from_assumptions_with_observations(
                                        db,
                                        bound_inst,
                                        scope,
                                        assumptions,
                                    );
                                lowering_cx.record_observations(db, norm_obs);
                                if bound_inst.def(db).assoc_ty(db, name).is_some() {
                                    candidates.push((
                                        bound_inst,
                                        TyId::assoc_ty(db, bound_inst.trait_ref(db), name),
                                    ));
                                }
                            }
                        }
                    }
                    if let Some(norm_assumptions) = assoc_ty_owner_holds_by_assumption(
                        db,
                        scope,
                        assumptions,
                        assoc_ty,
                        lowering_cx,
                    ) {
                        let (implied_bounds, imp_obs) =
                            assoc_type_implied_supertrait_bounds_with_observations(
                                db, trait_, assoc_name,
                            );
                        lowering_cx.record_observations(db, imp_obs);
                        for &bound in implied_bounds.list(db) {
                            let bound_inst = Binder::bind(trait_.into(), bound)
                                .instantiate(db, assoc_ty.trait_.args(db));
                            let (bound_inst, norm_obs) =
                                normalize_from_assumptions_with_observations(
                                    db,
                                    bound_inst,
                                    scope,
                                    norm_assumptions,
                                );
                            lowering_cx.record_observations(db, norm_obs);
                            if bound_inst.self_ty(db) == original_ty
                                && bound_inst.def(db).assoc_ty(db, name).is_some()
                            {
                                candidates.push((
                                    bound_inst,
                                    TyId::assoc_ty(db, bound_inst.trait_ref(db), name),
                                ));
                            }
                        }
                    }
                }
            }

            Ok(())
        });
    lowering_cx.record_observations(db, scratch_obs);
    res?;

    // Supertrait and contextual bounds can reach the same projection, e.g. a
    // method that restates a bound the enclosing trait already implies. Two
    // paths to one declaration are not an ambiguity.
    let mut seen = IndexSet::new();
    candidates.retain(|candidate| seen.insert(*candidate));

    // Apply trait visibility to impl candidates, including blanket impls.
    if search_impls && !matches!(original_ty.data(db), TyData::AssocTy(_)) {
        candidates = lookup
            .visible_candidates(
                db,
                AssocMember::Type(name),
                &enclosing,
                &pending,
                candidates.into_vec(),
                |(inst, _)| *inst,
            )
            .map_err(FindAssociatedTypeError::Pending)?
            .into();
    }

    Ok(candidates)
}

pub(crate) fn resolve_name_res_with_minter<'db>(
    db: &'db dyn HirAnalysisDb,
    nameres: &NameRes<'db>,
    path: PathId<'db>,
    scope: ScopeId<'db>,
    assumptions: PredicateListId<'db>,
    lowering_cx: &LoweringContext<'db>,
) -> PathResolutionResult<'db, PathRes<'db>> {
    // Argument types recurse back into resolution. A no-op callback keeps
    // reporting state out of the ordinary resolver's recursive frames.
    resolve_name_res_reporting(
        db,
        nameres,
        path,
        scope,
        assumptions,
        lowering_cx,
        |_, _| {},
    )
}

fn resolve_name_res_reporting<'db>(
    db: &'db dyn HirAnalysisDb,
    nameres: &NameRes<'db>,
    path: PathId<'db>,
    scope: ScopeId<'db>,
    assumptions: PredicateListId<'db>,
    lowering_cx: &LoweringContext<'db>,
    report: impl Fn(Option<usize>, &InvalidCause<'db>),
) -> PathResolutionResult<'db, PathRes<'db>> {
    let apply = |ty, args: &[TyId<'db>]| {
        let mut obs = crate::analysis::semantic::access::trust::EvalObservations::EMPTY;
        let res = TyId::foldl_reporting_operands_with_observations(
            db,
            ty,
            args,
            |index, cause| report(Some(index), cause),
            |arg, expected| lowering_cx.record_const_operand(db, arg, expected),
            &mut obs,
        );
        lowering_cx.record_observations(db, obs);
        res
    };
    // Lowered only by the resolutions that apply them: lowering arguments that
    // are then rejected or ignored repeats the whole nested lowering whenever a
    // caller resolves the path again in another namespace.
    let args = || {
        let owner = match nameres.kind {
            NameResKind::Scope(ScopeId::Item(item)) => GenericParamOwner::from_item_opt(item),
            _ => None,
        };
        lower_generic_arg_list_reporting(
            db,
            path.generic_args(db),
            owner,
            scope,
            assumptions,
            lowering_cx,
            |index, cause| report(Some(index), cause),
        )
    };
    let res = match nameres.kind {
        NameResKind::Prim(prim) => {
            let ty = TyId::from_hir_prim_ty(db, prim);
            if ty.is_type_val(db).is_some() {
                let raw_args = path.generic_args(db).data(db);
                if raw_args.len() == 1
                    && let GenericArg::Kind(kind_bound) = &raw_args[0]
                {
                    let ty = match kind_bound {
                        Partial::Present(kb) => {
                            if crate::analysis::ty::ty_lower::kind_bound_has_param(kb) {
                                let cause = InvalidCause::NamedKindInType;
                                report(Some(0), &cause);
                                TyId::invalid(db, cause)
                            } else {
                                TyId::type_of_kind(
                                    db,
                                    crate::analysis::ty::ty_lower::lower_kind_in_scope(
                                        db, scope, kb,
                                    ),
                                )
                            }
                        }
                        Partial::Absent => TyId::invalid(db, InvalidCause::ParseError),
                    };
                    return Ok(PathRes::Ty(ty));
                }
            }
            PathRes::Ty(apply(ty, &args()))
        }
        NameResKind::Scope(scope_id) => match scope_id {
            ScopeId::Item(item) => match item {
                ItemKind::Struct(_) | ItemKind::Enum(_) => {
                    let adt_ref = AdtRef::try_from_item(item).unwrap();
                    // Only a declaration can supply a bare head. A projection
                    // may resolve to this ADT with arguments already supplied.
                    let usage = lowering_cx.constructor_use(path);
                    if matches!(
                        usage,
                        Some(
                            ConstructorUse::DynamicApplication | ConstructorUse::QuotedApplication
                        )
                    ) {
                        return Ok(PathRes::Ty(TyId::adt(db, adt_ref.as_adt(db))));
                    }
                    if let PathKind::BoundItem {
                        exact_constructor: true,
                        ..
                    } = path.kind(db)
                    {
                        let head = TyId::adt(db, adt_ref.as_adt(db));
                        return Ok(PathRes::Ty(apply(head, &args())));
                    }
                    let ty = ty_from_adtref(db, path, adt_ref, &args(), lowering_cx, &report)?;
                    if let Some(ConstructorUse::TypeValue(expected)) = usage
                        && !ty.has_invalid(db)
                        && !ty.kind(db).does_match(expected)
                    {
                        return Ok(PathRes::Ty(TyId::adt(db, adt_ref.as_adt(db))));
                    }
                    PathRes::Ty(ty)
                }
                ItemKind::Contract(contract) => {
                    // Contracts have no generic parameters
                    reject_generic_args(db, path)?;
                    PathRes::Ty(TyId::contract(db, contract))
                }

                ItemKind::Mod(_) | ItemKind::TopMod(_) => {
                    reject_generic_args(db, path)?;
                    PathRes::Mod(scope_id)
                }

                ItemKind::Func(func) => {
                    let func_def = func.as_callable(db).unwrap();
                    let ty = TyId::func(db, func_def);
                    // Generic args for callables are unified in the type-checker (for both call
                    // expressions and callable values), which knows how to align explicit args
                    // after implicit params like effect-provider generics).
                    //
                    // Applying them eagerly here via `foldl` would bind user generics to the wrong
                    // parameter slots once implicit params are prepended.
                    PathRes::Func(ty)
                }
                ItemKind::Const(const_) => {
                    reject_generic_args(db, path)?;
                    // Use semantic const type and preserve lowering observations.
                    let (ty, obs) = const_.ty_with_observations(db);
                    lowering_cx.record_observations(db, obs);
                    PathRes::Const(const_, ty)
                }

                ItemKind::TypeAlias(type_alias) => {
                    let alias = match lowering_cx.const_bodies() {
                        ConstBodyLowering::Eager => lower_type_alias(db, type_alias),
                        ConstBodyLowering::Deferred => lower_type_alias_deferred(db, type_alias),
                    };
                    lowering_cx.record_observations(db, alias.observations(db));
                    if matches!(
                        lowering_cx.constructor_use(path),
                        Some(ConstructorUse::DynamicApplication)
                    ) {
                        return Ok(PathRes::TyAlias(
                            alias.clone(),
                            alias.alias_to(db).instantiate_identity(),
                            None,
                        ));
                    }
                    let expected = alias.params(db).len();
                    let given = path.generic_args(db).len(db);
                    if given > expected {
                        return Err(PathResError::new(
                            PathResErrorKind::ArgNumMismatch { expected, given },
                            path,
                        ));
                    }
                    let (ty, args) =
                        alias.instantiate_reporting(db, &args(), lowering_cx, |_| None, &report);
                    PathRes::TyAlias(alias.clone(), ty, args)
                }

                ItemKind::Impl(impl_) => {
                    let base = impl_.ty(db);
                    PathRes::Ty(apply(base, &args()))
                }
                ItemKind::ImplTrait(impl_) => {
                    let base = impl_.ty(db);
                    PathRes::Ty(apply(base, &args()))
                }

                ItemKind::Trait(t) => {
                    if path.is_self_ty(db) {
                        let params = collect_generic_params(db, t.into());
                        let ty = params.trait_self(db).unwrap();
                        let ty = apply(ty, &args());
                        PathRes::Ty(ty)
                    } else {
                        // Pre-validate the paths written in the type arguments and associated
                        // type bindings of the trait path, at any depth, to surface domain
                        // errors (e.g., trait or value used where a type is expected) with
                        // precise spans in the name-resolution phase. A path that does not
                        // resolve yet, such as `Q::T` in `Option<Q::T>` before `Q: Ty` is
                        // collected, fails the trait path, so its bound waits for the others.
                        let mut family_args = SmallVec::<usize, 2>::new();
                        let mut explicit_index = 0;
                        for (arg_idx, arg) in path.generic_args(db).data(db).iter().enumerate() {
                            let mut walk = WrittenPathWalk::new(true);
                            if let Some((nth, result)) = trait_arg_path_error(
                                db,
                                arg,
                                scope,
                                assumptions,
                                lowering_cx,
                                &mut walk,
                            ) {
                                return Err(PathResError::new(
                                    PathResErrorKind::TraitGenericArgType {
                                        arg_idx,
                                        nth,
                                        into_families: true,
                                        result: Box::new(result),
                                    },
                                    path,
                                ));
                            }
                            if matches!(arg, GenericArg::Type(_) | GenericArg::Const(_)) {
                                if walk.saw_family {
                                    family_args.push(explicit_index);
                                }
                                explicit_index += 1;
                            }
                        }
                        let mut family_arg_failed = false;
                        let lowered = lower_trait_ref_impl_with_minter(
                            db,
                            path,
                            scope,
                            assumptions,
                            t,
                            lowering_cx,
                            |index| family_arg_failed = family_args.contains(&index),
                        );
                        match lowered {
                            Ok(t) => PathRes::Trait(t),
                            Err(_) if family_arg_failed => {
                                return Err(PathResError::new(
                                    PathResErrorKind::InvalidFamilyArg,
                                    path,
                                ));
                            }
                            Err(err) => return Err(PathResError::new(err.into(), path)),
                        }
                    }
                }

                ItemKind::StaticAssert(_) | ItemKind::Use(_) | ItemKind::Body(_) => unreachable!(),
            },
            ScopeId::GenericParam(parent, idx) => {
                let owner = GenericParamOwner::from_item_opt(parent).unwrap();
                let param_set = collect_generic_params(db, owner);
                let ty = param_set
                    .param_by_original_idx(db, idx as usize)
                    .unwrap_or_else(|| TyId::invalid(db, InvalidCause::Other));
                let ty = apply(ty, &args());
                PathRes::Ty(ty)
            }

            // A bare associated name inside its trait means `<Self as Trait<..>>`
            // with the trait's own parameters; the name itself takes no arguments.
            ScopeId::TraitType(t, idx) => {
                reject_generic_args(db, path)?;
                let trait_inst = trait_self_predicate(db, t);
                let assoc_ty_name = t.assoc_ty_by_index(db, idx as usize).name.unwrap();
                PathRes::Ty(TyId::assoc_ty(db, trait_inst.trait_ref(db), assoc_ty_name))
            }

            ScopeId::TraitConst(t, idx) => {
                reject_generic_args(db, path)?;
                let trait_inst = trait_self_predicate(db, t);
                let const_name = t.const_by_index(idx as usize).name(db).unwrap();
                PathRes::TraitConst(trait_inst.self_ty(db), trait_inst, const_name)
            }

            ScopeId::ImplConst(impl_, idx) => {
                let const_name = impl_.const_by_index(idx as usize).name(db).unwrap();
                let self_ty = impl_
                    .admissible_inherent_impl_ty(db)
                    .unwrap_or_else(|| TyId::invalid(db, InvalidCause::Other));
                PathRes::InherentConst(self_ty, impl_, const_name)
            }

            // A variant named by its enum type is resolved with that type;
            // here it was imported, so its enum takes default arguments.
            ScopeId::Variant(var) => {
                reject_generic_args(db, path)?;
                PathRes::EnumVariant(ResolvedVariant {
                    ty: ty_from_adtref(db, path, var.enum_.into(), &[], lowering_cx, &report)?,
                    variant: var,
                    path,
                })
            }
            ScopeId::FuncParam(item, idx) => {
                reject_generic_args(db, path)?;
                PathRes::FuncParam(item, idx)
            }
            ScopeId::Field(..) => unreachable!(),
            ScopeId::Block(..) => unreachable!(),
        },
    };
    Ok(res)
}

fn ty_from_adtref<'db>(
    db: &'db dyn HirAnalysisDb,
    path: PathId<'db>,
    adt_ref: AdtRef<'db>,
    args: &[TyId<'db>],
    lowering_cx: &LoweringContext<'db>,
    mut report: impl FnMut(Option<usize>, &InvalidCause<'db>),
) -> PathResolutionResult<'db, TyId<'db>> {
    let adt = adt_ref.as_adt(db);
    let ty = TyId::adt(db, adt);
    let completed_args = adt.param_set(db).complete_args(
        db,
        &[],
        args,
        DefaultApplication::StructuralMetadata(lowering_cx),
    );
    let applied = match completed_args {
        Ok(completed) => {
            let mut obs = crate::analysis::semantic::access::trust::EvalObservations::EMPTY;
            let res = TyId::foldl_reporting_operands_with_observations(
                db,
                ty,
                &completed,
                |index, cause| {
                    report((index < args.len()).then_some(index), cause);
                },
                |_, _| {},
                &mut obs,
            );
            lowering_cx.record_observations(db, obs);
            res
        }
        Err(error) => {
            if error.origin == ArgumentFailureOrigin::Application
                && !matches!(error.cause, InvalidCause::TooManyGenericArgs { .. })
            {
                report((!error.from_default).then_some(error.index), &error.cause);
            }
            TyId::invalid(db, error.into_application_cause())
        }
    };
    if let TyData::Invalid(InvalidCause::TooManyGenericArgs { expected, given }) = applied.data(db)
    {
        Err(PathResError::new(
            PathResErrorKind::ArgNumMismatch {
                expected: *expected,
                given: *given,
            },
            path,
        ))
    } else {
        Ok(applied)
    }
}

fn pick_type_domain_from_bucket<'db>(
    parent: Option<PathRes<'db>>,
    bucket: &NameResBucket<'db>,
    path: PathId<'db>,
) -> PathResolutionResult<'db, NameRes<'db>> {
    bucket
        .pick(NameDomain::TYPE)
        .clone()
        .map_err(|err| match err {
            NameResolutionError::NotFound => PathResError::new(
                PathResErrorKind::NotFound {
                    parent: parent.clone(),
                    bucket: bucket.clone(),
                },
                path,
            ),
            err => PathResError::from_name_res_error(err, path),
        })
}
