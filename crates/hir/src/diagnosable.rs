//! Semantic diagnostics helpers.
//!
//! This module is the home for traversal API helpers that produce
//! `TyDiagCollection` / diagnostics. Over time, diagnostic-focused
//! logic from `core::semantic` is being migrated here to keep the main
//! traversal surface free of diagnostic concerns.

use common::{compilation::Target, ingot::IngotKind};
use rustc_hash::{FxHashMap, FxHashSet};
use smallvec1::SmallVec;
use thin_vec::ThinVec;

use crate::analysis::HirAnalysisDb;
use crate::analysis::name_resolution;
use crate::analysis::ty;
use crate::analysis::ty::const_ty::ConstBodyLowering;
use crate::analysis::ty::diagnostics::{
    ConstraintDiagInfo, ExportIssue, KindParamIssue, TraitConstraintDiag, TraitLowerDiag,
    TyDiagCollection, TyLowerDiag, VariadicIssue,
};
use crate::analysis::ty::effects::EffectKeyKind;
use crate::analysis::ty::generic_defaults::{default_dependencies, type_default_diags};
use crate::analysis::ty::method_cmp::{ConstraintEntailment, classify_constraint_entailment};
use crate::analysis::ty::method_table::{MethodProbe, probe_method};
use crate::analysis::ty::normalize::{defined_by_itself, impl_assoc_ty_diverges, normalize_ty};
use crate::analysis::ty::shape::Shape;
use crate::analysis::ty::trait_lower::{lower_impl_trait, lower_impl_trait_header};
use crate::analysis::ty::trait_resolution::{
    PredicateListId, TraitSolveCx, constraint::collect_constraints, is_goal_satisfiable,
};
use crate::analysis::ty::ty_check::written_type_bounds;
use crate::analysis::ty::ty_def::{BorrowKind, PrimTy, ShapeMode, TyData, TyId};
use crate::analysis::ty::ty_error::{
    check_written_ty, emit_invalid_ty_error, has_non_visibility_written_ty_error,
    path_generic_args, trait_ref_arg_diags,
};
use crate::analysis::ty::ty_lower::generic_param_owner_assumptions;
use crate::hir_def::{
    Contract, Enum, EnumVariant, FieldParent, Func, FuncParamMode, GenericArg, GenericParam,
    GenericParamOwner, GenericParamView, IdentId, Impl, ImplTrait, ItemKind, ModeMarker, Partial,
    PathId, Struct, Trait, TypeAlias, TypeBound, VariantKind, WhereClauseOwner,
    scope_graph::ScopeId,
};
use crate::span::DynLazySpan;

use crate::analysis::ty::adt_def::AdtRef;
use crate::analysis::ty::binder::Binder;
use crate::analysis::ty::trait_def::{ImplementorId, TraitInstId, impls_for_trait_def};
use crate::semantic::{
    AssocBoundSource, EffectRequirementKey, FieldView, FuncParamView, ImplAssocTypeView,
    InherentImplAdmissibility, VariantView, WherePredicateBoundView, WherePredicateView,
    assoc_ty_value_diags, constraints_for, has_access_in_every_impl, header_constraints_for,
    param_env, returned_shapes, shape_contract_diag, signature_mentions_maybe_mut,
    trait_returns_shape, trait_self_predicate,
};

impl<'db> From<AssocBoundSource<'db>> for ConstraintDiagInfo<'db> {
    fn from(source: AssocBoundSource<'db>) -> Self {
        match source {
            AssocBoundSource::Written(assoc, idx) => Self::AssociatedType {
                bound_span: assoc.span().bounds().bound(idx).trait_bound().into(),
            },
            AssocBoundSource::Default(assoc, origin) => Self::Default {
                binder: assoc.span().name().into(),
                policy: origin.file,
            },
        }
    }
}

/// Unified "pull" diagnostics surface for HIR items and views.
pub trait Diagnosable<'db> {
    type Diagnostic;
    fn diags(self, db: &'db dyn HirAnalysisDb) -> Vec<Self::Diagnostic>;
}

/// Shared helper for duplicate name diagnostics.
pub(crate) fn check_duplicate_names<'db, F>(
    names: impl Iterator<Item = Option<IdentId<'db>>>,
    create_diag: F,
) -> SmallVec<[TyDiagCollection<'db>; 2]>
where
    F: Fn(SmallVec<[u16; 4]>) -> TyDiagCollection<'db>,
{
    let mut defs = FxHashMap::<IdentId<'db>, SmallVec<[u16; 4]>>::default();
    for (i, name) in names.enumerate() {
        if let Some(name) = name {
            defs.entry(name).or_default().push(i as u16);
        }
    }
    defs.into_values()
        .filter_map(|idxs| (idxs.len() > 1).then_some(create_diag(idxs)))
        .collect()
}

fn const_ty_mismatch_diag<'db>(
    span: DynLazySpan<'db>,
    expected: TyId<'db>,
    given: TyId<'db>,
) -> TyDiagCollection<'db> {
    TyLowerDiag::ConstTyMismatch {
        span,
        expected,
        given,
    }
    .into()
}

fn cyclic_trait_ref_diag<'db>(span: DynLazySpan<'db>, context: &str) -> TyDiagCollection<'db> {
    TraitConstraintDiag::InfiniteBoundRecursion(
        span,
        format!("cyclic trait reference prevented lowering this {context}"),
    )
    .into()
}

/// The diagnostic for a written trait bound whose path did not lower to a
/// trait.
fn trait_bound_lowering_diag<'db>(
    db: &'db dyn HirAnalysisDb,
    trait_ref: crate::hir_def::TraitRefId<'db>,
    span: crate::span::params::LazyTraitRefSpan<'db>,
    error: ty::trait_lower::TraitRefLowerError<'db>,
    context: &str,
) -> Option<TyDiagCollection<'db>> {
    use name_resolution::{ExpectedPathKind, PathResErrorKind, diagnostics::PathResDiag};
    use ty::trait_lower::TraitRefLowerError;

    match error {
        // The reference's argument diagnostics report a path written in an
        // argument that names no type, or an ill-kinded associated type binding.
        TraitRefLowerError::PathResError(err)
            if matches!(
                err.kind,
                PathResErrorKind::TraitGenericArgType { .. }
                    | PathResErrorKind::AssocArgKindMismatch { .. }
            ) =>
        {
            None
        }
        TraitRefLowerError::PathResError(err) => {
            let path = trait_ref.path(db).to_opt()?;
            err.into_diag(db, path, span.path(), ExpectedPathKind::Trait)
        }
        TraitRefLowerError::InvalidDomain(res) => {
            let ident = trait_ref.path(db).to_opt()?.ident(db).to_opt()?;
            Some(PathResDiag::ExpectedTrait(span.path().into(), ident, res.kind_name()).into())
        }
        TraitRefLowerError::SelfKindMismatch { expected, actual } => Some(
            TraitConstraintDiag::TraitArgKindMismatch {
                span,
                expected,
                actual,
            }
            .into(),
        ),
        TraitRefLowerError::Cycle => Some(cyclic_trait_ref_diag(span.path().into(), context)),
        TraitRefLowerError::UnsafeLocalBoundBlanketImpl | TraitRefLowerError::Ignored => None,
    }
}

/// Reports the associated types `inst` binds that the bounds in scope define
/// by themselves, as `T: A<Out = (T::Out, u8)>` defines `Out`.
fn self_defined_assoc_ty_diags<'db>(
    db: &'db dyn HirAnalysisDb,
    inst: TraitInstId<'db>,
    span: DynLazySpan<'db>,
    scope: ScopeId<'db>,
    assumptions: PredicateListId<'db>,
) -> Vec<TyDiagCollection<'db>> {
    inst.assoc_type_bindings(db)
        .keys()
        .filter_map(|binding| {
            let projection = inst.project_assoc_ty(db, binding.name)?;
            Some(
                binding
                    .mode
                    .map_or(projection, |mode| projection.with_shape_mode(db, mode)),
            )
        })
        .filter(|&projection| defined_by_itself(db, projection, scope, assumptions))
        .map(|projection| TraitConstraintDiag::SelfDefinedAssocTy(span.clone(), projection).into())
        .collect()
}

impl<'db> WherePredicateView<'db> {
    /// Aggregate diagnostics for this where-predicate:
    /// - Written-type errors in the subject, as for any written type
    /// - Const-subject and concrete-subject errors, which end the predicate
    /// - Per-bound trait diagnostics
    /// - Per-bound kind consistency
    pub fn diags(self, db: &'db dyn HirAnalysisDb) -> Vec<TyDiagCollection<'db>> {
        let (Some(hir_ty), Some(subject)) = (self.hir_pred(db).ty.to_opt(), self.subject_ty(db))
        else {
            return Vec::new();
        };

        let owner_item = ItemKind::from(self.clause.owner);
        let assumptions = header_constraints_for(db, owner_item);
        let mut out = check_written_ty(
            db,
            owner_item.scope(),
            hir_ty,
            self.span().ty(),
            assumptions,
            ty::const_ty::ConstBodyLowering::Eager,
        );
        let span = self.span().ty().into();

        if !ty::scope_allows_all_primitives(db, owner_item.scope())
            && ty::normalize::normalize_ty(db, subject, owner_item.scope(), assumptions)
                .contains_denied_primitive(db, Some(owner_item.scope()))
        {
            out.push(
                TyLowerDiag::GpuU64RequiresCapability {
                    span: self.span().ty().into(),
                }
                .into(),
            );
        }
        if subject.is_const_ty(db) {
            out.push(TraitConstraintDiag::ConstTyBound(span, subject).into());
            return out;
        }

        // An impl's where clause may bound a concrete type to decide when the
        // impl applies. A function item is already reported as not a type.
        if !subject.has_invalid(db)
            && !subject.has_param(db)
            && !subject.has_projection(db)
            && !matches!(owner_item, ItemKind::Impl(_) | ItemKind::ImplTrait(_))
        {
            if !subject.contains_func(db) {
                out.push(TraitConstraintDiag::ConcreteTypeBound(span, subject).into());
            }
            return out;
        }

        out.extend(self.bound_diags(db, subject));
        out
    }
}

impl<'db> WherePredicateBoundView<'db> {
    /// Diagnostics for this trait bound, given an explicit subject type.
    /// Mirrors legacy visitor behavior for path errors, kind mismatch, and satisfiability.
    pub(crate) fn diags_for_subject(
        self,
        db: &'db dyn HirAnalysisDb,
        subject: ty::ty_def::TyId<'db>,
    ) -> Vec<TyDiagCollection<'db>> {
        use ty::trait_lower;
        use ty::trait_resolution::{
            check_trait_requirements, check_trait_requirements_without_self,
            explicit_trait_ref_arg_count,
        };

        let mut out = Vec::new();
        let owner_item = ItemKind::from(self.pred.clause.owner);
        if self.mode(db) == ModeMarker::MaybeMut
            && !matches!(
                owner_item,
                ItemKind::Func(_) | ItemKind::Impl(_) | ItemKind::ImplTrait(_)
            )
        {
            out.push(TyLowerDiag::MaybeMutBound(self.span().into()).into());
        }
        let scope = owner_item.scope();
        let assumptions = header_constraints_for(db, owner_item);
        let is_trait_self_subject =
            matches!(owner_item, ItemKind::Trait(_)) && self.pred.is_self_subject(db);
        let tr = self.trait_ref(db);
        let span = self.trait_ref_span();
        out.extend(trait_ref_arg_diags(
            db,
            tr,
            span.clone(),
            scope,
            assumptions,
        ));

        match trait_lower::lower_trait_ref(db, subject, tr, scope, assumptions, None) {
            // A bound gives an associated shape no mode.
            Ok(inst) if ty::shape::names_shape_without_mode(db, &inst) => {
                out.push(TyLowerDiag::ShapeWithoutMode(span.into()).into());
            }
            Ok(inst) => {
                out.extend(self_defined_assoc_ty_diags(
                    db,
                    inst,
                    span.clone().into(),
                    scope,
                    param_env(db, owner_item),
                ));
                // A bound on an associated type of a parameter is the caller's
                // to prove. Its subject, as any written type, has its bounds
                // checked with the item's written types.
                if inst.self_ty(db).contains_assoc_ty_of_param(db) {
                    return out;
                }

                // A trait's `Self: Bound` is a requirement on its implementors,
                // which provide what the bound's trait requires of `Self`. The
                // rest must hold here.
                let solve_cx = ty::trait_resolution::TraitSolveCx::new(db, scope)
                    .with_assumptions(param_env(db, owner_item));
                let explicit_args = explicit_trait_ref_arg_count(db, tr);
                let wf = if is_trait_self_subject {
                    check_trait_requirements_without_self(db, solve_cx, inst, explicit_args)
                } else {
                    check_trait_requirements(db, solve_cx, inst, explicit_args)
                };
                out.extend(wf.diag(db, span.into(), false));
            }
            Err(error) => out.extend(trait_bound_lowering_diag(
                db,
                tr,
                span,
                error,
                "trait bound",
            )),
        }

        out
    }

    /// Diagnostics for this trait bound, deriving the subject from the predicate's LHS.
    /// Returns a single-element vec with the subject error if subject lowering fails.
    pub fn diags(self, db: &'db dyn HirAnalysisDb) -> Vec<TyDiagCollection<'db>> {
        let subject = match self.pred.subject_ty(db) {
            Some(s) => s,
            None => return Vec::new(),
        };
        self.diags_for_subject(db, subject)
    }
}

impl<'db> Func<'db> {
    pub fn diags_const_fn(self, db: &'db dyn HirAnalysisDb) -> Vec<TyDiagCollection<'db>> {
        // Const-safety diagnostics are handled by the const-check pass on the body.
        let _ = db;
        Vec::new()
    }

    /// Diagnostics related to parameters (duplicate names/labels).
    pub fn diags_parameters(self, db: &'db dyn HirAnalysisDb) -> Vec<TyDiagCollection<'db>> {
        let mut diags: Vec<_> =
            check_duplicate_names(self.params(db).map(|v| v.name(db)), |idxs| {
                TyLowerDiag::DuplicateArgName(self, idxs).into()
            })
            .into_iter()
            .collect();
        // The body binds a parameter pattern.
        if self.body(db).is_none() {
            diags.extend(
                self.params(db)
                    .filter(|param| param.hir(db).is_some_and(|param| param.is_destructured()))
                    .map(|param| {
                        TyLowerDiag::DestructuredParamWithoutBody(param.span().into()).into()
                    }),
            );
        }
        diags
    }

    /// Diagnostics related to the explicit return type (kind/const checks).
    pub fn diags_return(self, db: &'db dyn HirAnalysisDb) -> Vec<TyDiagCollection<'db>> {
        let mut diags = Vec::new();
        if self.has_explicit_return_ty(db) {
            // First, surface name-resolution/path-domain errors on the return type itself
            let errors = self.check_ret_ty(db);
            if !errors.is_empty() {
                return errors;
            }

            // Then run kind/const checks on the lowered semantic type.
            let ret = self.return_ty(db);
            let span: DynLazySpan<'db> = self.span().ret_ty().into();
            if ret.is_const_ty(db) {
                diags.push(TyLowerDiag::NormalTypeExpected { span, given: ret }.into());
            } else if !ret.is_star_kind(db) {
                diags.push(TyLowerDiag::ExpectedStarKind(span).into());
            }
        }
        // Only a use of its result calls a `mut?` function at `mut`. A result
        // that failed to parse, and a `mut?` on a `uses` entry naming a row
        // (3-0078), are reported already.
        if signature_mentions_maybe_mut(db, self, |effect| !self.names_row(db, effect))
            && !self.return_ty(db).has_invalid(db)
            && self.return_shape(db, Some(BorrowKind::Ref))
                == self.return_shape(db, Some(BorrowKind::Mut))
        {
            let span = if self.has_explicit_return_ty(db) {
                self.span().ret_ty().into()
            } else {
                self.span().name().into()
            };
            diags.push(TyLowerDiag::MaybeMutWithoutResult(span).into());
        }
        diags
    }

    /// An `#[unsafe(export)]` function is public, and its caller supplies it no
    /// generic arguments. A C caller supplies no effects either; a WebAssembly
    /// export takes the effects of the root effect, `std::wasm::Host`.
    pub fn diags_export(self, db: &'db dyn HirAnalysisDb) -> Vec<TyDiagCollection<'db>> {
        if !self.is_exported(db) {
            return Vec::new();
        }
        let wasm = db.compilation_settings().target(db) == Target::Wasm;
        [
            (!self.vis(db).is_pub()).then(|| (self.span().name().into(), ExportIssue::NotPub)),
            GenericParamOwner::Func(self)
                .params_list(db)
                .has_declared_params(db)
                .then(|| (self.span().generic_params().into(), ExportIssue::Generic)),
            (!wasm && !self.declared_effects(db).data(db).is_empty())
                .then(|| (self.span().effects().into(), ExportIssue::Effects)),
        ]
        .into_iter()
        .flatten()
        .map(|(span, issue)| TyLowerDiag::InvalidExport { span, issue }.into())
        .collect()
    }

    /// Runtime entries, exported functions, and non-`core`/`std` `extern`
    /// function signatures cannot pass or return compile-time-only types on
    /// any target.
    pub fn diags_foreign_compile_time_types(
        self,
        db: &'db dyn HirAnalysisDb,
    ) -> Vec<TyDiagCollection<'db>> {
        let is_foreign_extern = self.is_extern(db)
            && !matches!(
                self.top_mod(db).ingot(db).kind(db),
                IngotKind::Core | IngotKind::Std
            );
        let is_exported = self.is_exported(db);
        let is_runtime_entry =
            self.is_main_entry(db) || self.is_test(db) || self.is_manual_contract_root(db);
        if !is_foreign_extern && !is_exported && !is_runtime_entry {
            return Vec::new();
        }
        let (param_pos, ret_pos) = if is_exported {
            (
                "an exported function parameter",
                "an exported function return type",
            )
        } else if is_runtime_entry {
            (
                "a runtime function parameter",
                "a runtime function return type",
            )
        } else {
            (
                "an `extern` function parameter",
                "an `extern` function return type",
            )
        };
        use crate::analysis::ty::adt_def::RuntimeShape;
        let assumptions = self.assumptions(db);
        let scope = self.scope();
        let mut diags = Vec::new();
        for (idx, param) in self.params(db).enumerate() {
            let ty = ty::normalize::normalize_ty(db, param.ty(db), scope, assumptions);
            if ty.has_invalid(db) {
                continue;
            }
            let shape = ty.runtime_shape(db, assumptions);
            if shape != RuntimeShape::Representable {
                diags.push(
                    TyLowerDiag::CompileTimeOnlyType {
                        shape,
                        span: self.span().params().param(idx).ty().into(),
                        ty,
                        position: param_pos,
                    }
                    .into(),
                );
            }
        }
        if self.has_explicit_return_ty(db) {
            let ret = ty::normalize::normalize_ty(db, self.return_ty(db), scope, assumptions);
            if !ret.has_invalid(db) {
                let shape = ret.runtime_shape(db, assumptions);
                if shape != RuntimeShape::Representable {
                    diags.push(
                        TyLowerDiag::CompileTimeOnlyType {
                            shape,
                            span: self.span().ret_ty().into(),
                            ty: ret,
                            position: ret_pos,
                        }
                        .into(),
                    );
                }
            }
        }
        diags
    }

    /// A variadic `extern` function is a C function that native code calls
    /// as it is declared: without generic arguments or effects, and not at
    /// compile time. Each fixed parameter takes one C integer register, and
    /// the result is a C scalar or nothing. Unlike another `extern`
    /// function's, its signature is checked in `core` and `std` too.
    pub fn diags_variadic(self, db: &'db dyn HirAnalysisDb) -> Vec<TyDiagCollection<'db>> {
        if !self.is_variadic(db) {
            return Vec::new();
        }
        use crate::analysis::ty::adt_def::RuntimeShape;
        let is_non_builtin = !matches!(
            self.top_mod(db).ingot(db).kind(db),
            IngotKind::Core | IngotKind::Std
        );
        let assumptions = self.assumptions(db);
        let scope = self.scope();
        let reported_ct_only = |ty: TyId<'db>| {
            is_non_builtin && {
                let normalized = ty::normalize::normalize_ty(db, ty, scope, assumptions);
                !normalized.has_invalid(db)
                    && normalized.runtime_shape(db, assumptions) != RuntimeShape::Representable
            }
        };
        // A generic parameter is reported as such.
        let no_c_form =
            |ty: TyId<'db>| !(ty.has_invalid(db) || ty.has_param(db) || is_c_scalar(db, ty));
        let c_abi = |span: DynLazySpan<'db>, ty, mutable| {
            TyDiagCollection::from(TyLowerDiag::InvalidCAbi {
                span,
                ty,
                mutable,
                exported: false,
            })
        };
        let ret = self.return_ty(db);
        let types = self
            .params(db)
            .enumerate()
            .filter_map(|(idx, param)| {
                let ty = param.ty(db);
                if reported_ct_only(ty) {
                    return None;
                }
                let mutable = param.mode_at(db, None) == FuncParamMode::Mut;
                (mutable || no_c_form(ty))
                    .then(|| c_abi(self.span().params().param(idx).ty().into(), ty, mutable))
            })
            .chain(
                (!reported_ct_only(ret)
                    && no_c_form(ret)
                    && ret != TyId::unit(db)
                    && !ret.is_never(db))
                .then(|| c_abi(self.span().ret_ty().into(), ret, false)),
            );
        [
            (db.compilation_settings().target(db) != Target::Native).then(|| {
                (
                    self.span().params().variadic().into(),
                    VariadicIssue::NotNative,
                )
            }),
            GenericParamOwner::Func(self)
                .params_list(db)
                .has_declared_params(db)
                .then(|| (self.span().generic_params().into(), VariadicIssue::Generic)),
            (!self.declared_effects(db).data(db).is_empty())
                .then(|| (self.span().effects().into(), VariadicIssue::Effects)),
            self.is_const(db)
                .then(|| (self.span().const_kw().into(), VariadicIssue::Const)),
        ]
        .into_iter()
        .flatten()
        .map(|(span, issue)| TyLowerDiag::InvalidVariadic { span, issue }.into())
        .chain(types)
        .collect()
    }

    /// Natively, `main` returns an exit status or nothing, and a function that C
    /// calls or that calls C passes only values with a C form. `core` and `std`
    /// declare compiler intrinsics as `extern` too.
    pub fn diags_native_signature(self, db: &'db dyn HirAnalysisDb) -> Vec<TyDiagCollection<'db>> {
        if db.compilation_settings().target(db) != Target::Native {
            return Vec::new();
        }
        use crate::analysis::ty::adt_def::RuntimeShape;
        let assumptions = self.assumptions(db);
        let scope = self.scope();
        let is_ct_only = |ty: TyId<'db>| {
            let normalized = ty::normalize::normalize_ty(db, ty, scope, assumptions);
            !normalized.has_invalid(db)
                && normalized.runtime_shape(db, assumptions) != RuntimeShape::Representable
        };
        let ret = self.return_ty(db);
        let mut diags = Vec::new();
        if self.is_main_entry(db)
            && ret != TyId::unit(db)
            && ret.as_prim(db) != Some(PrimTy::I32)
            && !ret.has_invalid(db)
            && !is_ct_only(ret)
        {
            diags.push(
                TyLowerDiag::InvalidMainReturn {
                    span: self.span().ret_ty().into(),
                    ty: ret,
                }
                .into(),
            );
        }
        let exported = self.is_exported(db);
        // `diags_variadic` checks a variadic function's signature.
        let foreign = self.is_extern(db)
            && !self.is_variadic(db)
            && !matches!(
                self.top_mod(db).ingot(db).kind(db),
                IngotKind::Core | IngotKind::Std
            );
        if !exported && !foreign {
            return diags;
        }
        let invalid = |span: DynLazySpan<'db>, ty, mutable| {
            TyDiagCollection::from(TyLowerDiag::InvalidCAbi {
                span,
                ty,
                mutable,
                exported,
            })
        };
        diags.extend(self.params(db).enumerate().filter_map(|(idx, param)| {
            let ty = param.ty(db);
            if is_ct_only(ty) {
                return None;
            }
            let mutable = param.mode_at(db, None) == FuncParamMode::Mut;
            (mutable || !has_c_form(db, ty))
                .then(|| invalid(self.span().params().param(idx).ty().into(), ty, mutable))
        }));
        if !is_ct_only(ret) && !(has_c_form(db, ret) || ret.is_never(db)) {
            diags.push(invalid(self.span().ret_ty().into(), ret, false));
        }
        diags
    }

    /// A row's components carry their own modes, so a `uses` entry naming a
    /// row takes no `mut?`. An effect is identified by its key, so a `uses`
    /// list names each key once; an implementation's row spliced into its
    /// method's list counts as written there.
    pub fn diags_effects(self, db: &'db dyn HirAnalysisDb) -> Vec<TyDiagCollection<'db>> {
        let mut diags: Vec<TyDiagCollection<'db>> = self
            .declared_effects(db)
            .data(db)
            .iter()
            .enumerate()
            .filter(|(_, effect)| effect.mode == ModeMarker::MaybeMut && self.names_row(db, effect))
            .map(|(idx, _)| {
                TyLowerDiag::MaybeMutRowEffect {
                    span: self.span().effects().param_idx(idx).into(),
                    entry: true,
                }
                .into()
            })
            .collect();
        let requirements = self.effect_requirements(db, None);
        // A body binds each effect of a type or trait key by its name.
        if self.body(db).is_some() {
            let bound: Vec<_> = requirements
                .iter()
                .filter(|requirement| {
                    matches!(
                        requirement.key.kind(),
                        EffectKeyKind::Type | EffectKeyKind::Trait
                    )
                })
                .collect();
            for (idx, requirement) in bound.iter().enumerate() {
                let origin = self.effect_origin(db, requirement.binding_idx as usize);
                if let Some(first) = bound[..idx]
                    .iter()
                    .find(|first| first.binding_name == requirement.binding_name)
                    && let first_origin = self.effect_origin(db, first.binding_idx as usize)
                    // Two of one row's effects are its implementation's error.
                    && first_origin != origin
                {
                    diags.push(
                        TyLowerDiag::EffectNameBoundTwice {
                            span: self.span().effects().param_idx(origin).into(),
                            first: self.span().effects().param_idx(first_origin).into(),
                            name: requirement.binding_name,
                        }
                        .into(),
                    );
                }
            }
        }
        for (idx, requirement) in requirements.iter().enumerate() {
            let origin = self.effect_origin(db, requirement.binding_idx as usize);
            if requirement.key != EffectRequirementKey::Other
                && let Some(first) = requirements[..idx]
                    .iter()
                    .find(|first| first.key == requirement.key)
                && let first_origin = self.effect_origin(db, first.binding_idx as usize)
                // Two of one row's effects are its implementation's error.
                && first_origin != origin
            {
                diags.push(
                    TyLowerDiag::EffectKeyNamedTwice {
                        span: self.span().effects().param_idx(origin).ty().into(),
                        first: self.span().effects().param_idx(first_origin).ty().into(),
                        key: requirement.binding_ty,
                    }
                    .into(),
                );
            }
        }
        diags
    }

    /// A `#[view]` type is taken only by view and `mut` parameters and
    /// access results. A `mut` view points into an owner its session holds
    /// mutably, so a projection yielding one holds a mutable input or
    /// effect; an `unsafe` one leaves that to its caller. A `mut?` function
    /// is checked at both of its modes.
    pub fn diags_view_types(self, db: &'db dyn HirAnalysisDb) -> Vec<TyDiagCollection<'db>> {
        let normalize =
            |ty| ty::normalize::normalize_ty(db, ty, self.scope(), self.assumptions(db));
        let mut diags: Vec<TyDiagCollection<'db>> = Vec::new();
        for &mode in self.modes(db) {
            let params = self.params(db).filter_map(|param| {
                let (ty, position) = param
                    .input_modes(db, mode)
                    .into_iter()
                    .find_map(|(mode, ty)| ty::shape::view_param_misuse(db, mode, normalize(ty)))?;
                Some((param.span().into(), ty, position))
            });
            let shape = self
                .return_shape(db, mode)
                .cloned()
                .unwrap_or_else(|| Shape::Owned(normalize(self.return_ty(db))));
            let ret = shape
                .view_misuse(db)
                .map(|(ty, position)| (self.span().ret_ty().into(), ty, position));
            let holds_mutably = self
                .params(db)
                .flat_map(|param| param.input_modes(db, mode))
                .any(|(mode, _)| mode == FuncParamMode::Mut)
                || self
                    .effect_requirements(db, mode)
                    .iter()
                    .any(|effect| effect.is_mut);
            let unheld_mut_view = shape
                .mut_view(db)
                .filter(|_| !holds_mutably && !self.is_unsafe(db))
                .map(|ty| {
                    (
                        self.span().ret_ty().into(),
                        ty,
                        "yielded by `mut` from a projection that holds nothing mutably",
                    )
                });
            for diag in params
                .chain(ret)
                .chain(unheld_mut_view)
                .map(|(span, ty, mode)| TyLowerDiag::ViewTypeMode { span, ty, mode }.into())
            {
                if !diags.contains(&diag) {
                    diags.push(diag);
                }
            }
        }
        diags
    }

    /// A state-only type is never a value: no `own` parameter takes one
    /// and no function returns one by value.
    pub fn diags_state_only_types(self, db: &'db dyn HirAnalysisDb) -> Vec<TyDiagCollection<'db>> {
        let normalize =
            |ty| ty::normalize::normalize_ty(db, ty, self.scope(), self.assumptions(db));
        let params = self.params(db).filter_map(|param| {
            let (ty, collection) =
                param
                    .input_modes(db, None)
                    .into_iter()
                    .find_map(|(mode, ty)| {
                        let ty = normalize(ty);
                        (mode == FuncParamMode::Own)
                            .then(|| ty.pinned_part(db).map(|collection| (ty, collection)))?
                    })?;
            Some((param.span().into(), ty, collection, "an `own` parameter"))
        });
        // The owned parts of a return are the same at every mode.
        let ret = self
            .return_shape(db, self.modes(db)[0])
            .cloned()
            .unwrap_or_else(|| Shape::Owned(normalize(self.return_ty(db))))
            .state_only_value(db)
            .map(|(ty, collection)| {
                (
                    self.span().ret_ty().into(),
                    ty,
                    collection,
                    "returned by value",
                )
            });
        params
            .chain(ret)
            .map(|(span, ty, collection, position)| {
                TyLowerDiag::StateOnlyValue {
                    span,
                    ty,
                    collection,
                    position,
                }
                .into()
            })
            .collect()
    }

    /// Target root provider types (`std::{native,wasm,gpu}::Host`,
    /// `std::evm::effects::Evm`) cannot appear as non-`self` function
    /// parameters or return types.
    pub fn diags_root_effect_types(self, db: &'db dyn HirAnalysisDb) -> Vec<TyDiagCollection<'db>> {
        self.target_signature_diags(db, |ty| {
            ty::normalize::normalize_ty(db, ty, self.scope(), self.assumptions(db))
        })
    }

    pub(crate) fn target_signature_diags(
        self,
        db: &'db dyn HirAnalysisDb,
        normalize: impl Fn(TyId<'db>) -> TyId<'db>,
    ) -> Vec<TyDiagCollection<'db>> {
        let mut out = Vec::new();
        for (arg, span) in ty::ty_error::written_signature_args(db, self) {
            let ty = normalize(*arg);
            if ty.contains_root_only_provider(db) {
                out.push(
                    TyLowerDiag::RootEffectTypeInValuePosition {
                        span: span.clone(),
                        ty,
                        position: "a signature argument",
                    }
                    .into(),
                );
            } else if ty.contains_denied_primitive(db, Some(self.scope())) {
                out.push(TyLowerDiag::GpuU64RequiresCapability { span: span.clone() }.into());
            }
        }
        for param in self.params(db) {
            if param.is_self_param(db) {
                continue;
            }
            let ty = normalize(param.ty(db));
            if ty.contains_root_only_provider(db) {
                out.push(
                    TyLowerDiag::RootEffectTypeInValuePosition {
                        span: param.span().into(),
                        ty,
                        position: "a function parameter",
                    }
                    .into(),
                );
            }
        }
        let ret_ty = normalize(self.return_ty(db));
        if ret_ty.contains_root_only_provider(db) {
            out.push(
                TyLowerDiag::RootEffectTypeInValuePosition {
                    span: self.span().ret_ty().into(),
                    ty: ret_ty,
                    position: "a function return type",
                }
                .into(),
            );
        }
        if !ty::scope_allows_all_primitives(db, self.scope()) {
            for param in self.params(db) {
                let param_ty = normalize(param.ty(db));
                if param_ty.contains_denied_primitive(db, Some(self.scope())) {
                    out.push(
                        TyLowerDiag::GpuU64RequiresCapability {
                            span: param.span().into(),
                        }
                        .into(),
                    );
                }
            }
            if ret_ty.contains_denied_primitive(db, Some(self.scope())) {
                out.push(
                    TyLowerDiag::GpuU64RequiresCapability {
                        span: self.span().ret_ty().into(),
                    }
                    .into(),
                );
            }
        }
        out
    }

    /// Diagnostics for function parameter types:
    /// - For all params: star kind required and reject const types
    /// - For self param: enforce exact `Self` type shape
    ///   Note: WF/invalid errors are still surfaced via the general type walker.
    pub fn diags_param_types(self, db: &'db dyn HirAnalysisDb) -> Vec<TyDiagCollection<'db>> {
        self.params(db).flat_map(|v| v.diags(db)).collect()
    }
}

impl<'db> Diagnosable<'db> for FuncParamView<'db> {
    type Diagnostic = TyDiagCollection<'db>;

    fn diags(self, db: &'db dyn HirAnalysisDb) -> Vec<Self::Diagnostic> {
        self.ty_diags(db)
    }
}

impl<'db> Diagnosable<'db> for TypeAlias<'db> {
    type Diagnostic = TyDiagCollection<'db>;

    fn diags(self, db: &'db dyn HirAnalysisDb) -> Vec<Self::Diagnostic> {
        let mut out = self.ty_errors(db);
        out.extend(GenericParamOwner::TypeAlias(self).diags(db));
        if out.is_empty()
            && !ty::ingot_exempt_from_target_prim_gate(self.scope().ingot(db).kind(db))
        {
            let normalized = ty::normalize::normalize_ty(
                db,
                self.ty(db),
                self.scope(),
                constraints_for(db, self.into()),
            );
            if !normalized.has_invalid(db) {
                if normalized.contains_root_only_provider(db) {
                    out.push(
                        TyLowerDiag::RootEffectTypeInValuePosition {
                            span: self.span().ty().into(),
                            ty: normalized,
                            position: "a type alias",
                        }
                        .into(),
                    );
                } else if normalized.contains_denied_primitive(db, Some(self.scope())) {
                    out.push(
                        TyLowerDiag::GpuU64RequiresCapability {
                            span: self.span().ty().into(),
                        }
                        .into(),
                    );
                }
            }
        }
        out
    }
}

impl<'db> Trait<'db> {
    /// Diagnostics for associated type defaults, in the trait's context: the
    /// written type, as an impl's value is checked, and its declared bounds.
    pub fn diags_assoc_defaults(self, db: &'db dyn HirAnalysisDb) -> Vec<TyDiagCollection<'db>> {
        let mut diags = Vec::new();
        let assumptions = param_env(db, self.into());
        let solve_cx =
            ty::trait_resolution::TraitSolveCx::new(db, self.scope()).with_assumptions(assumptions);
        for assoc in self.assoc_types(db) {
            let (Some(hir), Some(default_ty)) = (assoc.default_hir(db), assoc.default_ty(db))
            else {
                continue;
            };
            let value_diags = assoc_ty_value_diags(
                db,
                self.into(),
                Some(assoc),
                assoc.is_shape(db),
                hir,
                default_ty,
                assoc.span().ty(),
            );
            // A default whose bounds don't hold is reported with the trait's
            // written types, and what it must satisfy isn't checked.
            if !value_diags.is_empty() || written_type_bounds(db, self.into()).is_ill_formed(hir) {
                diags.extend(value_diags);
                continue;
            }
            // A default shape keeps the contract an impl's does.
            if assoc.is_shape(db)
                && let Some(name) = assoc.name(db)
                && let Some(diag) = shape_contract_diag(
                    db,
                    Some(self),
                    name,
                    default_ty,
                    assumptions,
                    assoc.span().ty().into(),
                )
            {
                diags.push(diag);
                continue;
            }
            for (trait_inst, source) in assoc.bound_pairs(db, default_ty, self.self_param(db)) {
                match ty::trait_resolution::is_goal_satisfiable(db, solve_cx, trait_inst) {
                    ty::trait_resolution::GoalSatisfiability::Satisfied(_) => {}
                    ty::trait_resolution::GoalSatisfiability::UnSat(_) => {
                        diags.push(
                            TraitConstraintDiag::TraitBoundNotSat {
                                span: assoc.span().ty().into(),
                                primary_goal: trait_inst,
                                unsat_subgoal: None,
                                required_by: Some(source.into()),
                            }
                            .into(),
                        );
                    }
                    _ => {}
                }
            }
        }
        diags
    }

    /// Diagnostics for associated-type bounds, as in `type Item: Has<1>`:
    /// bounds that are `mut?`, references that fail to lower, and the types
    /// their arguments and bindings write.
    pub fn diags_assoc_type_bounds(self, db: &'db dyn HirAnalysisDb) -> Vec<TyDiagCollection<'db>> {
        use ty::trait_resolution::{
            TraitSolveCx, check_trait_requirements_without_self, explicit_trait_ref_arg_count,
        };

        let scope = self.scope();
        let assumptions = constraints_for(db, self.into());
        let self_ty = self.self_param(db);
        let formal = trait_self_predicate(db, self).trait_ref(db);
        let solve_cx = TraitSolveCx::new(db, scope).with_assumptions(param_env(db, self.into()));
        let mut diags = Vec::new();
        for assoc in self.assoc_types(db) {
            // A bound's subject is the associated type, as the trait's
            // assumptions read it; an unnamed one is a parse error.
            let Some(name) = assoc.name(db) else {
                continue;
            };
            let subject = TyId::assoc_ty(db, formal, name);
            let actual_kind = subject.kind(db);
            for (idx, kb) in assoc.raw_kind_bounds(db) {
                let span = assoc.span().bounds().bound(idx).kind_bound();
                if matches!(kb, crate::hir_def::KindBound::Shape)
                    || ty::ty_lower::kind_bound_has_param(kb)
                {
                    diags.push(TyLowerDiag::KindBoundNotAllowed(span.into()).into());
                    continue;
                }
                let expected = ty::ty_lower::lower_kind_in_scope(db, scope, kb);
                if !actual_kind.does_match(&expected) {
                    diags.push(
                        TyLowerDiag::InconsistentKindBound {
                            span: span.into(),
                            ty: subject,
                            bound: expected,
                        }
                        .into(),
                    );
                }
            }
            for bound in assoc.bounds(db) {
                let bound_span = assoc.span().bounds().bound(bound.index());
                // A trait has no mode for a `mut?` bound to be at.
                if bound.mode(db) == ModeMarker::MaybeMut {
                    diags.push(TyLowerDiag::MaybeMutBound(bound_span.clone().into()).into());
                }
                let tr = bound.trait_ref(db);
                let span = bound_span.trait_bound();
                diags.extend(trait_ref_arg_diags(
                    db,
                    tr,
                    span.clone(),
                    scope,
                    assumptions,
                ));
                match ty::trait_lower::lower_trait_ref(
                    db,
                    subject,
                    tr,
                    scope,
                    assumptions,
                    Some(self_ty),
                ) {
                    // A bound gives an associated shape no mode.
                    Ok(inst) if ty::shape::names_shape_without_mode(db, &inst) => {
                        diags.push(TyLowerDiag::ShapeWithoutMode(span.into()).into());
                    }
                    // The arguments a bound passes, and the bound trait's
                    // requirements on them, must hold; its requirements on
                    // the associated type fall to the impls that define it.
                    Ok(inst) => {
                        diags.extend(self_defined_assoc_ty_diags(
                            db,
                            inst,
                            span.clone().into(),
                            scope,
                            param_env(db, self.into()),
                        ));
                        diags.extend(
                            check_trait_requirements_without_self(
                                db,
                                solve_cx,
                                inst,
                                explicit_trait_ref_arg_count(db, tr),
                            )
                            .diag(db, span.into(), true),
                        );
                    }
                    Err(error) => diags.extend(trait_bound_lowering_diag(
                        db,
                        tr,
                        span,
                        error,
                        "associated type bound",
                    )),
                }
            }
        }
        diags
    }

    /// Diagnostics for effect rows given values in the trait itself.
    pub fn diags_access_defaults(self, db: &'db dyn HirAnalysisDb) -> Vec<TyDiagCollection<'db>> {
        self.rows(db)
            .iter()
            .filter(|row| row.effects.is_some())
            .filter_map(|row| {
                Some(
                    TraitLowerDiag::AccessItemDefault {
                        primary: self.span().name().into(),
                        name: row.name.to_opt()?,
                    }
                    .into(),
                )
            })
            .collect()
    }

    /// Diagnostics for duplicate member names declared within this trait.
    pub fn diags_duplicate_members(self, db: &'db dyn HirAnalysisDb) -> Vec<TyDiagCollection<'db>> {
        let mut diags = Vec::new();
        for is_shape in [false, true] {
            diags_duplicate_names(
                self.assoc_types(db)
                    .filter(|t| t.is_shape(db) == is_shape)
                    .filter_map(|t| t.name(db).map(|n| (n, t.span().name().into()))),
                &mut diags,
            );
        }
        diags_duplicate_names(
            self.assoc_consts(db)
                .filter_map(|c| c.name(db).map(|n| (n, c.span().name().into())))
                .chain(
                    self.methods(db)
                        .filter_map(|m| m.name(db).to_opt().map(|n| (n, m.span().name().into()))),
                ),
            &mut diags,
        );
        diags_duplicate_names(
            self.rows(db).iter().enumerate().filter_map(|(idx, r)| {
                r.name
                    .to_opt()
                    .map(|n| (n, self.span().item_list().assoc_row(idx).name().into()))
            }),
            &mut diags,
        );
        diags
    }

    /// Diagnostics for generic parameter issues (duplicates, defined in parent).
    pub fn diags_generic_params(self, db: &'db dyn HirAnalysisDb) -> Vec<TyDiagCollection<'db>> {
        let owner = GenericParamOwner::Trait(self);
        let mut out: Vec<TyDiagCollection> = owner.diags_check_duplicate_names(db).collect();
        out.extend(owner.diags_params_defined_in_parent(db));
        out
    }

    /// Diagnostics for super-traits: a reference that does not lower to a
    /// trait, one whose implementor kind `Self` does not match, and one that
    /// is not well-formed.
    pub fn diags_super_traits(self, db: &'db dyn HirAnalysisDb) -> Vec<TyDiagCollection<'db>> {
        use ty::trait_resolution::{check_trait_requirements, explicit_trait_ref_arg_count};

        let mut diags = Vec::new();
        let scope = self.scope();
        let assumptions = header_constraints_for(db, self.into());
        let self_ty = self.self_param(db);
        for view in self.super_trait_refs(db) {
            let trait_ref = view.trait_ref(db);
            diags.extend(trait_ref_arg_diags(
                db,
                trait_ref,
                view.span(),
                scope,
                assumptions,
            ));
            let inst = match ty::trait_lower::lower_trait_ref(
                db,
                self_ty,
                trait_ref,
                scope,
                assumptions,
                None,
            ) {
                Ok(inst) => inst,
                Err(error) => {
                    diags.extend(trait_bound_lowering_diag(
                        db,
                        trait_ref,
                        view.span(),
                        error,
                        "super-trait bound",
                    ));
                    continue;
                }
            };

            diags.extend(self_defined_assoc_ty_diags(
                db,
                inst,
                view.span().into(),
                scope,
                param_env(db, self.into()),
            ));
            diags.extend(
                check_trait_requirements(
                    db,
                    ty::trait_resolution::TraitSolveCx::new(db, scope)
                        .with_assumptions(param_env(db, self.into())),
                    inst,
                    explicit_trait_ref_arg_count(db, trait_ref),
                )
                .diag(db, view.span().into(), true),
            );
        }
        diags
    }
}

impl<'db> Impl<'db> {
    /// Impl-specific preconditions and implementor-type diagnostics.
    /// Generic parameter diagnostics are handled by `Diagnosable::diags`.
    pub fn diags_preconditions(self, db: &'db dyn HirAnalysisDb) -> Vec<TyDiagCollection<'db>> {
        use ty::diagnostics::ImplDiag;

        // A visibility error leaves the target type usable for inherent-impl
        // admissibility and well-formedness checks; any other written-type
        // error (or a function target) stops here.
        let mut out = self.check_ty(db);
        if has_non_visibility_written_ty_error(&out) || self.ty(db).is_func(db) {
            return out;
        }
        if !ty::scope_allows_all_primitives(db, self.scope())
            && ty::normalize::normalize_ty(
                db,
                self.ty(db),
                self.scope(),
                constraints_for(db, self.into()),
            )
            .contains_denied_primitive(db, Some(self.scope()))
        {
            out.push(
                TyLowerDiag::GpuU64RequiresCapability {
                    span: self.span().target_ty().into(),
                }
                .into(),
            );
        }
        match self.inherent_impl_admissibility(db) {
            InherentImplAdmissibility::NotAllowed { ty, is_nominal }
                if !self.ty_is_ill_formed(db) =>
            {
                // A goal is named as written, with its subject.
                let is_goal = ty.kind(db).yields_constraint();
                let shown = if is_goal { ty } else { ty.base_ty(db) };
                out.push(
                    ImplDiag::InherentImplIsNotAllowed {
                        primary: self.span().target_ty().into(),
                        ty: shown.pretty_print(db).to_string(),
                        is_nominal,
                        is_goal,
                    }
                    .into(),
                );
                return out;
            }
            InherentImplAdmissibility::InvalidTy { ty } => {
                if out.is_empty() {
                    out.extend(ty::ty_error::emit_invalid_ty_error(
                        db,
                        ty,
                        self.span().target_ty().into(),
                    ));
                }
                return out;
            }
            // A part written ill-formed is reported with the impl's written
            // types, and the normalized type only if none is.
            InherentImplAdmissibility::IllFormed { wf, .. } if !self.ty_is_ill_formed(db) => {
                out.extend(wf.diag(db, self.span().target_ty().into(), true));
            }
            InherentImplAdmissibility::Admissible { .. }
            | InherentImplAdmissibility::NotAllowed { .. }
            | InherentImplAdmissibility::IllFormed { .. } => {}
        }

        out
    }

    /// Declaration diagnostics for associated consts in inherent impl blocks:
    /// every const must have a value, and body checking runs in `BodyAnalysisPass`.
    pub fn diags_assoc_consts(self, db: &'db dyn HirAnalysisDb) -> Vec<TyDiagCollection<'db>> {
        use ty::diagnostics::ImplDiag;

        let mut diags = Vec::new();
        let assumptions = constraints_for(db, self.into());
        let target_enum = self
            .admissible_inherent_impl_ty(db)
            .and_then(|ty| ty.as_enum(db));
        let mut seen: rustc_hash::FxHashMap<IdentId<'db>, DynLazySpan<'db>> = Default::default();
        for impl_const in self.assoc_consts(db) {
            let Some(name) = impl_const.name(db) else {
                continue;
            };

            let name_span: DynLazySpan = impl_const.span().name().into();
            // Duplicate within this same impl block.
            if let Some(first_span) = seen.get(&name) {
                diags.push(
                    ImplDiag::InherentConstConflict {
                        primary: name_span.clone(),
                        conflict_with: first_span.clone(),
                        const_name: name,
                    }
                    .into(),
                );
                continue;
            }
            seen.insert(name, name_span.clone());

            // Conflict with an overlapping *other* inherent impl block. Caught
            // here so an unreferenced duplicate is still diagnosed (path
            // resolution would otherwise only report it at a use site).
            if let Some(other) =
                crate::analysis::name_resolution::earliest_conflicting_inherent_const_impl(
                    db, self, name,
                )
                && let Some(conflict_with) = other
                    .assoc_consts(db)
                    .find(|c| c.name(db) == Some(name))
                    .map(|c| c.span().name().into())
            {
                diags.push(
                    ImplDiag::InherentConstConflict {
                        primary: name_span,
                        conflict_with,
                        const_name: name,
                    }
                    .into(),
                );
                continue;
            }

            // A const sharing a variant's name could never be referenced
            // (variants take precedence in path resolution), so reject it.
            if let Some(enum_) = target_enum
                && let Some(variant) = enum_.variants(db).find(|v| v.name(db) == Some(name))
            {
                let variant_span = EnumVariant::new(enum_, variant.idx).span().name().into();
                diags.push(
                    ImplDiag::InherentConstShadowsVariant {
                        primary: name_span,
                        variant_span,
                        const_name: name,
                    }
                    .into(),
                );
                continue;
            }

            // A const that shares a name with an inherent function shadows it:
            // `S::name` resolves to the const, so the function is unreachable.
            if let Some(fn_span) = name_resolution::shadowed_inherent_fn_for_const(db, self, name) {
                diags.push(
                    ImplDiag::InherentConstShadowsFn {
                        primary: name_span,
                        fn_span,
                        const_name: name,
                    }
                    .into(),
                );
                continue;
            }

            if impl_const.value_body(db).is_none() {
                diags.push(
                    ImplDiag::InherentConstMissingValue {
                        primary: impl_const.span().ty().into(),
                        const_name: name,
                    }
                    .into(),
                );
                continue;
            }

            // Report unresolvable/invalid type annotations; checking the body
            // against an invalid expected type would only produce noise.
            if let Some(hir_ty) = impl_const.hir_ty(db) {
                let errors = check_written_ty(
                    db,
                    self.scope(),
                    hir_ty,
                    impl_const.span().ty(),
                    assumptions,
                    ConstBodyLowering::Eager,
                );
                if !errors.is_empty() {
                    diags.extend(errors);
                } else if let Some(ty) = impl_const.ty(db) {
                    let normalized = ty::normalize::normalize_ty(db, ty, self.scope(), assumptions);
                    diags.extend(ty::ty_check::const_type_diag(
                        db,
                        impl_const.span().ty().into(),
                        normalized,
                    ));
                }
            }

            // The const value body is type-checked by `BodyAnalysisPass`, which
            // surfaces a value/declared-type mismatch as a plain `TypeMismatch`
            // (same as a top-level `const`); nothing is reported for it here.
        }
        diags
    }
}

impl<'db> ImplTrait<'db> {
    /// Diagnostics for the types the header's trait reference writes as
    /// arguments. An impl defines its associated types in its body, so a
    /// binding written in its header is also rejected.
    fn diags_header_trait_ref_args(self, db: &'db dyn HirAnalysisDb) -> Vec<TyDiagCollection<'db>> {
        let Some(tr) = self.hir_trait_ref(db).to_opt() else {
            return Vec::new();
        };
        let span = self.span().trait_ref();
        let mut diags = trait_ref_arg_diags(
            db,
            tr,
            span.clone(),
            self.scope(),
            param_env(db, self.into()),
        );
        if let Some(path) = tr.path(db).to_opt() {
            diags.extend(
                path_generic_args(db, path, span.path()).filter_map(|(arg, span)| match arg {
                    GenericArg::AssocType(binding) => Some(
                        TraitLowerDiag::ImplHeaderAssocTypeBinding {
                            span: span.into(),
                            name: binding.name.to_opt()?,
                        }
                        .into(),
                    ),
                    _ => None,
                }),
            );
        }
        diags
    }

    /// A `#[view]` type has no copies.
    fn diags_view_copy(
        self,
        db: &'db dyn HirAnalysisDb,
        implementor: ImplementorId<'db>,
    ) -> Option<TyDiagCollection<'db>> {
        let ty = implementor.self_ty(db);
        let copy = ty::corelib::resolve_core_trait(db, self.scope(), &["marker", "Copy"])?;
        (ty.is_view(db) && implementor.trait_def(db) == copy).then(|| {
            TyLowerDiag::ViewTypeMode {
                span: self.span().ty().into(),
                ty,
                mode: "`Copy`",
            }
            .into()
        })
    }

    /// A copy copies every field, so a `Copy` type's fields are `Copy` under
    /// the implementation's bounds.
    fn diags_copy_fields(
        self,
        db: &'db dyn HirAnalysisDb,
        implementor: ImplementorId<'db>,
    ) -> Option<TyDiagCollection<'db>> {
        let copy = ty::corelib::resolve_core_trait(db, self.scope(), &["marker", "Copy"])?;
        if implementor.trait_def(db) != copy {
            return None;
        }
        let ty = implementor.self_ty(db);
        // A view or state-only type has no copies at all.
        if ty.is_view(db) || ty.pinned_part(db).is_some() {
            return None;
        }
        let args = ty.generic_args(db);
        let assumptions = constraints_for(db, self.into());
        let field_ty = ty
            .adt_def(db)?
            .fields(db)
            .iter()
            .flat_map(|variant| variant.iter_types(db))
            .map(|field| field.instantiate(db, args))
            .find(|&field| !ty::ty_is_copy(db, self.scope(), field, assumptions))?;
        Some(
            ty::diagnostics::ImplDiag::CopyFieldNotCopy {
                primary: self.span().ty().into(),
                ty,
                field_ty,
            }
            .into(),
        )
    }

    /// `Copy` for a bare type parameter would cover types the other `Copy`
    /// checks never see, which inspect the implementation's own self type.
    fn diags_blanket_copy(
        self,
        db: &'db dyn HirAnalysisDb,
        implementor: ImplementorId<'db>,
    ) -> Option<TyDiagCollection<'db>> {
        let copy = ty::corelib::resolve_core_trait(db, self.scope(), &["marker", "Copy"])?;
        (implementor.trait_def(db) == copy && implementor.self_ty(db).is_param(db)).then(|| {
            ty::diagnostics::ImplDiag::BlanketCopy {
                primary: self.span().ty().into(),
            }
            .into()
        })
    }

    /// A state-only type has no copies.
    fn diags_state_only_copy(
        self,
        db: &'db dyn HirAnalysisDb,
        implementor: ImplementorId<'db>,
    ) -> Option<TyDiagCollection<'db>> {
        let ty = implementor.self_ty(db);
        let copy = ty::corelib::resolve_core_trait(db, self.scope(), &["marker", "Copy"])?;
        let collection = ty.pinned_part(db)?;
        (implementor.trait_def(db) == copy).then(|| {
            TyLowerDiag::StateOnlyValue {
                span: self.span().ty().into(),
                ty,
                collection,
                position: "`Copy`",
            }
            .into()
        })
    }

    /// The `drop` of a `Drop` implementation, if it declares effects.
    fn drop_with_effects(
        self,
        db: &'db dyn HirAnalysisDb,
        implementor: ImplementorId<'db>,
    ) -> Option<Func<'db>> {
        let drop = ty::corelib::resolve_core_trait(db, self.scope(), &["ops", "Drop"])?;
        if implementor.trait_def(db) != drop {
            return None;
        }
        self.methods(db)
            .find(|func| !func.declared_effects(db).data(db).is_empty())
    }

    /// A drop runs for every value of a type, where no call is written, so
    /// `Drop` covers the whole of a struct or enum type that has no copies.
    /// Its `drop` declaring effects is diagnosed with the trait's methods.
    fn diags_drop(
        self,
        db: &'db dyn HirAnalysisDb,
        implementor: ImplementorId<'db>,
    ) -> Option<TyDiagCollection<'db>> {
        let drop = ty::corelib::resolve_core_trait(db, self.scope(), &["ops", "Drop"])?;
        if implementor.trait_def(db) != drop {
            return None;
        }
        let primary: DynLazySpan<'db> = self.span().ty().into();
        let ty = implementor.self_ty(db);
        if ty.is_view(db) {
            return Some(
                TyLowerDiag::ViewTypeMode {
                    span: primary,
                    ty,
                    mode: "`Drop`",
                }
                .into(),
            );
        }
        if let Some(collection) = ty.pinned_part(db) {
            return Some(
                TyLowerDiag::StateOnlyValue {
                    span: primary,
                    ty,
                    collection,
                    position: "`Drop`",
                }
                .into(),
            );
        }
        let args = ty.generic_args(db);
        let distinct_params = args
            .iter()
            .enumerate()
            .all(|(index, arg)| arg.as_generic_param(db).is_some() && !args[..index].contains(arg));
        let Some(adt) = ty.adt_def(db).filter(|_| distinct_params) else {
            return Some(ty::diagnostics::ImplDiag::DropImplNotGeneric { primary, ty }.into());
        };
        // Any `Copy` implementation counts, whatever its bounds: a conditional
        // one would still make some instances both copied and destroyed. Only
        // the type's own ingot can implement a core trait for it.
        let copy = ty::corelib::resolve_core_trait(db, self.scope(), &["marker", "Copy"])?;
        let adt_ty = ty.base_ty(db);
        if impls_for_trait_def(db, adt.ingot_view(db), copy)
            .iter()
            .any(|implementor| implementor.self_ty(db).base_ty(db) == adt_ty)
        {
            return Some(ty::diagnostics::ImplDiag::DropOnCopy { primary, ty }.into());
        }
        let declared =
            collect_constraints(db, adt.adt_ref(db).generic_owner()).instantiate(db, args);
        let stricter_bounds: ThinVec<_> = collect_constraints(db, self.into())
            .instantiate_identity()
            .list(db)
            .iter()
            .copied()
            .filter(|goal| {
                !declared.list(db).contains(goal)
                    && classify_constraint_entailment(is_goal_satisfiable(
                        db,
                        TraitSolveCx::new(db, self.scope()).with_assumptions(declared),
                        *goal,
                    )) != ConstraintEntailment::Proven
            })
            .collect();
        (!stricter_bounds.is_empty()).then(|| {
            ty::diagnostics::ImplDiag::DropStricterBound {
                primary,
                ty,
                stricter_bounds,
            }
            .into()
        })
    }

    /// An implementation of an `unsafe trait` is an `unsafe impl`, and only
    /// one is.
    fn diags_unsafe_impl(
        self,
        db: &'db dyn HirAnalysisDb,
        implementor: ImplementorId<'db>,
    ) -> Option<TyDiagCollection<'db>> {
        let trait_ = implementor.trait_def(db);
        (trait_.is_unsafe(db) != self.is_unsafe(db)).then(|| {
            ty::diagnostics::ImplDiag::UnsafeImplMismatch {
                primary: self.span().trait_ref().into(),
                trait_,
            }
            .into()
        })
    }

    /// A pin is a state space, or another pinned type's: the `Space` of an
    /// implementation of `core::marker::Pinned`.
    fn diags_pin(
        self,
        db: &'db dyn HirAnalysisDb,
        implementor: ImplementorId<'db>,
    ) -> Option<TyDiagCollection<'db>> {
        let pinned = ty::corelib::resolve_core_trait(db, self.scope(), &["marker", "Pinned"])?;
        let name = IdentId::new(db, "Space".to_string());
        let idx = self
            .types(db)
            .iter()
            .position(|assoc| assoc.name.to_opt() == Some(name))?;
        (implementor.trait_def(db) == pinned
            && !implementor.assoc_ty(db, name)?.has_invalid(db)
            && !ty::provider::is_state_pin(db, self))
        .then(|| {
            ty::diagnostics::ImplDiag::PinNotStateSpace {
                primary: self.span().associated_type(idx).ty().into(),
            }
            .into()
        })
    }

    fn diags_compiler_implemented_trait(
        self,
        db: &'db dyn HirAnalysisDb,
        implementor: ImplementorId<'db>,
    ) -> Option<TyDiagCollection<'db>> {
        let trait_ = implementor.trait_def(db);
        let structural = Some(trait_) == ty::ownership::marker(db, self.scope())
            || Some(trait_)
                == ty::corelib::resolve_core_trait(db, self.scope(), &["marker", "Clearable"]);
        structural.then(|| {
            ty::diagnostics::ImplDiag::CompilerImplementedTrait {
                primary: self.span().trait_ref().into(),
                trait_,
            }
            .into()
        })
    }

    /// Lower the implementor view and report validity diagnostics (WF, conflicts, kind mismatch).
    /// Returns the implementor view if successful, or None if critical errors occurred.
    pub(crate) fn diags_implementor_validity(
        self,
        db: &'db dyn HirAnalysisDb,
    ) -> (Option<ImplementorId<'db>>, Vec<TyDiagCollection<'db>>) {
        self.implementor_with_errors(db)
    }

    /// Diagnostics for duplicate associated types, shapes, consts, and effect
    /// rows within this `impl Trait` block (duplicate methods are reported by
    /// `diags_method_conformance`, which accounts for `mut?` dual bodies).
    pub fn diags_duplicate_members(self, db: &'db dyn HirAnalysisDb) -> Vec<TyDiagCollection<'db>> {
        let mut diags = Vec::new();
        // The result is the second argument in the callable syntax's span.
        let header_output = self.callable_output_conflicts(db).then(|| {
            let args = self.span().trait_ref().path().segment(0).generic_args();
            let result = args.arg(1).into_assoc_type_arg().ty();
            (ty::closure::out_ident(db), result.into())
        });
        for is_shape in [false, true] {
            let body_types = self.types(db).iter().enumerate().filter_map(|(idx, t)| {
                let name = t.name.to_opt().filter(|_| t.is_shape == is_shape)?;
                Some((name, self.span().associated_type(idx).name().into()))
            });
            let header = header_output.iter().filter(|_| !is_shape).cloned();
            diags_duplicate_names(header.chain(body_types), &mut diags);
        }
        diags_duplicate_names(
            self.assoc_consts(db)
                .filter_map(|c| c.name(db).map(|n| (n, c.span().name().into()))),
            &mut diags,
        );
        diags_duplicate_names(
            self.rows(db).iter().enumerate().filter_map(|(idx, r)| {
                r.name
                    .to_opt()
                    .map(|n| (n, self.span().item_list().assoc_row(idx).name().into()))
            }),
            &mut diags,
        );
        diags
    }

    /// Diagnostics for missing associated types and types not declared in the trait.
    pub fn diags_assoc_types(self, db: &'db dyn HirAnalysisDb) -> Vec<TyDiagCollection<'db>> {
        use ty::diagnostics::ImplDiag;
        use ty::trait_lower::lower_impl_trait;

        let mut diags = Vec::new();
        let Some(implementor) = lower_impl_trait(db, self) else {
            return diags;
        };
        let trait_hir = implementor.trait_def(db);
        let impl_types = implementor.types(db);

        for (idx, assoc) in self.types(db).iter().enumerate() {
            let Some(name) = assoc.name.to_opt() else {
                continue;
            };
            let primary = self.span().associated_type(idx).name().into();
            match trait_hir.assoc_ty(db, name) {
                None => diags.push(
                    ImplDiag::TypeNotDefinedInTrait {
                        primary,
                        trait_: trait_hir,
                        type_name: name,
                    }
                    .into(),
                ),
                // A shape is given by `shape`, a type by `type`.
                Some(decl) if decl.is_shape() != assoc.is_shape => diags.push(
                    ImplDiag::AssocShapeMismatch {
                        primary,
                        trait_: trait_hir,
                        name,
                        is_shape: decl.is_shape(),
                    }
                    .into(),
                ),
                Some(_)
                    if let Some(projection) = implementor.trait_(db).project_assoc_ty(db, name)
                        && defined_by_itself(
                            db,
                            projection,
                            self.scope(),
                            param_env(db, self.into()),
                        ) =>
                {
                    diags.push(TraitConstraintDiag::SelfDefinedAssocTy(primary, projection).into())
                }
                Some(_) => {}
            }
        }

        for assoc in trait_hir.assoc_types(db) {
            let Some(name) = assoc.name(db) else { continue };
            let has_impl = impl_types.get(&name).is_some();
            let has_default = assoc.default_ty(db).is_some();
            if !has_impl && !has_default {
                diags.push(
                    ImplDiag::MissingAssociatedType {
                        primary: self.span().ty().into(),
                        type_name: name,
                        trait_: trait_hir,
                    }
                    .into(),
                );
            }
            // A default the impl takes over is the impl's definition.
            if has_default
                && !self
                    .types(db)
                    .iter()
                    .any(|written| written.name.to_opt() == Some(name))
                && let Some(projection) = implementor.trait_(db).project_assoc_ty(db, name)
                && defined_by_itself(db, projection, self.scope(), param_env(db, self.into()))
            {
                diags.push(
                    TraitConstraintDiag::SelfDefinedAssocTy(self.span().ty().into(), projection)
                        .into(),
                );
            }
        }
        diags
    }

    /// Diagnostics for the super-trait shapes the trait's methods return:
    /// each has an access in this impl (6-0040). A shape its own trait
    /// returns is checked where an impl gives it.
    fn diags_super_trait_shapes(
        self,
        db: &'db dyn HirAnalysisDb,
        implementor: ImplementorId<'db>,
    ) -> Vec<TyDiagCollection<'db>> {
        let trait_ = implementor.trait_def(db);
        let assumptions = param_env(db, self.into());
        returned_shapes(db, implementor.trait_(db))
            .into_iter()
            .filter(|assoc| {
                let decl = assoc.trait_.def(db);
                if decl == trait_ || trait_returns_shape(db, decl, assoc.name) {
                    return false;
                }
                let value =
                    TyId::new(db, TyData::AssocTy(*assoc)).with_shape_mode(db, ShapeMode::Ref);
                let value = normalize_ty(db, value, self.scope(), assumptions);
                !value.has_invalid(db)
                    && !has_access_in_every_impl(db, assumptions, &value.as_shape_part(db))
            })
            .map(|assoc| {
                ty::diagnostics::ImplDiag::ShapeWithoutAccess {
                    primary: self.span().trait_ref().into(),
                    name: assoc.name,
                    trait_,
                }
                .into()
            })
            .collect()
    }

    /// Diagnostics for effect rows: each one the trait declares, and none
    /// naming itself.
    pub fn diags_access_items(self, db: &'db dyn HirAnalysisDb) -> Vec<TyDiagCollection<'db>> {
        use ty::diagnostics::ImplDiag;
        use ty::trait_lower::lower_impl_trait;

        let Some(implementor) = lower_impl_trait(db, self) else {
            return Vec::new();
        };
        let trait_ = implementor.trait_def(db);
        let primary = || DynLazySpan::from(self.span().ty());
        let mut diags: Vec<TyDiagCollection<'db>> = self
            .rows(db)
            .iter()
            .filter_map(|row| {
                let name = row.name.to_opt()?;
                (!trait_
                    .rows(db)
                    .iter()
                    .any(|row| row.name.to_opt() == Some(name)))
                .then(|| {
                    ImplDiag::AccessItemNotDefinedInTrait {
                        primary: primary(),
                        trait_,
                        name,
                    }
                    .into()
                })
            })
            .collect();
        // A row has no mode, so none of its effects is `mut?`, and names
        // each key once and binds each name once.
        let assumptions = constraints_for(db, self.into());
        for (row_idx, row) in self.rows(db).iter().enumerate() {
            let span = |idx| self.span().item_list().assoc_row(row_idx).param_idx(idx);
            let mut keys = Vec::new();
            let mut names = Vec::new();
            for (idx, effect) in row
                .effects
                .iter()
                .flat_map(|effects| effects.data(db).iter().enumerate())
            {
                if effect.mode == ModeMarker::MaybeMut {
                    diags.push(
                        TyLowerDiag::MaybeMutRowEffect {
                            span: span(idx).into(),
                            entry: false,
                        }
                        .into(),
                    );
                }
                let Some(key_ty) = effect.key_ty.to_opt() else {
                    continue;
                };
                let key = ty::effects::resolve_effect_key(db, key_ty, self.scope(), assumptions)
                    .into_requirement_key(db);
                if key == EffectRequirementKey::Other {
                    continue;
                }
                // A row a row names binds no name.
                if key.key_row().is_none()
                    && let Some(name) = effect.binding_name(db)
                {
                    if let Some((_, first)) = names.iter().find(|(known, _)| *known == name) {
                        diags.push(
                            TyLowerDiag::EffectNameBoundTwice {
                                span: span(idx).into(),
                                first: span(*first).into(),
                                name,
                            }
                            .into(),
                        );
                    } else {
                        names.push((name, idx));
                    }
                }
                if let Some((_, first)) = keys.iter().find(|(known, _)| *known == key) {
                    diags.push(
                        TyLowerDiag::EffectKeyNamedTwice {
                            span: span(idx).ty().into(),
                            first: span(*first).ty().into(),
                            key: key_ty,
                        }
                        .into(),
                    );
                } else {
                    keys.push((key, idx));
                }
            }
        }
        // A row whose components name rows must end in effects:
        // `uses E = Self::E` names only itself.
        if let Ok(inst) = self.trait_inst_result(db) {
            for (row, name) in trait_
                .rows(db)
                .iter()
                .enumerate()
                .filter_map(|(row, decl)| Some((row, decl.name.to_opt()?)))
            {
                if ty::effects::rows::row_key_cycles(
                    db,
                    ty::effects::rows::RowKey {
                        inst,
                        row: row as u16,
                    },
                    self.scope(),
                    constraints_for(db, self.into()),
                ) {
                    diags.push(
                        ImplDiag::CyclicEffectRow {
                            primary: primary(),
                            name,
                        }
                        .into(),
                    );
                }
            }
        }
        diags
    }

    /// Diagnostics for missing associated consts (required by the trait).
    pub fn diags_missing_assoc_consts(
        self,
        db: &'db dyn HirAnalysisDb,
    ) -> Vec<TyDiagCollection<'db>> {
        use ty::diagnostics::ImplDiag;
        use ty::trait_lower::lower_impl_trait;

        let mut diags = Vec::new();
        let Some(implementor) = lower_impl_trait(db, self) else {
            return diags;
        };
        let trait_hir = implementor.trait_def(db);

        // Check that all required trait consts are implemented
        for trait_const in trait_hir.assoc_consts(db) {
            let Some(name) = trait_const.name(db) else {
                continue;
            };
            let has_impl = self.const_(db, name).is_some();
            let has_default = trait_const.has_default(db);
            if !has_impl && !has_default {
                diags.push(
                    ImplDiag::MissingAssociatedConst {
                        primary: self.span().ty().into(),
                        const_name: name,
                        trait_: trait_hir,
                    }
                    .into(),
                );
            }
        }
        diags
    }

    /// Diagnostics for associated const values and validity.
    pub fn diags_assoc_consts(self, db: &'db dyn HirAnalysisDb) -> Vec<TyDiagCollection<'db>> {
        use ty::diagnostics::ImplDiag;

        let Some(implementor) = lower_impl_trait(db, self) else {
            return Vec::new();
        };
        let trait_hir = implementor.trait_def(db);
        let trait_args = implementor.trait_(db).args(db);

        let mut diags = Vec::new();
        for impl_const in self.assoc_consts(db) {
            let Some(name) = impl_const.name(db) else {
                continue;
            };

            if trait_hir.const_(db, name).is_some() {
                // Const is defined in trait - check it has a value
                if !impl_const.has_value(db) {
                    diags.push(
                        ImplDiag::MissingAssociatedConstValue {
                            primary: impl_const.span().ty().into(),
                            const_name: name,
                            trait_: trait_hir,
                        }
                        .into(),
                    );
                }
            } else {
                // Const is not defined in trait
                diags.push(
                    ImplDiag::ConstNotDefinedInTrait {
                        primary: impl_const.span().name().into(),
                        trait_: trait_hir,
                        const_name: name,
                    }
                    .into(),
                );
            }
        }

        // Validate the impl const's declared (header) type: surface lowering
        // errors, and require it to match the trait's declaration. Body
        // checking lives in the body analysis pass.
        for impl_const in self.assoc_consts(db) {
            let Some(name) = impl_const.name(db) else {
                continue;
            };
            let Some(impl_header_ty) = impl_const.ty(db) else {
                continue;
            };
            let scope = self.scope();
            let assumptions = constraints_for(db, self.into());
            let errors = impl_const.hir_ty(db).map_or_else(Vec::new, |hir_ty| {
                check_written_ty(
                    db,
                    scope,
                    hir_ty,
                    impl_const.span().ty(),
                    assumptions,
                    ConstBodyLowering::Eager,
                )
            });
            if !errors.is_empty()
                || impl_const.hir_ty(db).is_some_and(|hir_ty| {
                    written_type_bounds(db, self.into()).is_ill_formed(hir_ty)
                })
            {
                diags.extend(errors);
                continue;
            }
            if impl_header_ty.has_invalid(db) {
                if let Some(diag) = impl_header_ty.emit_diag(db, impl_const.span().ty().into()) {
                    diags.push(diag);
                }
                continue;
            }
            let normalized_header_ty =
                ty::normalize::normalize_ty(db, impl_header_ty, self.scope(), assumptions);
            diags.extend(ty::ty_check::const_type_diag(
                db,
                impl_const.span().ty().into(),
                normalized_header_ty,
            ));

            let Some(trait_const) = trait_hir.const_(db, name) else {
                continue;
            };
            let Some(expected) = trait_const.ty_binder(db) else {
                continue;
            };
            let expected_ty = expected.instantiate(db, trait_args);
            if expected_ty.has_invalid(db) {
                continue;
            }

            let expected_ty = normalize_ty(db, expected_ty, scope, assumptions);
            let impl_header_ty = normalize_ty(db, impl_header_ty, scope, assumptions);
            if expected_ty != impl_header_ty {
                diags.push(
                    ImplDiag::ConstTyMismatchWithTrait {
                        primary: impl_const.span().ty().into(),
                        trait_decl_span: trait_const.span().ty().into(),
                        const_name: name,
                        trait_ty: expected_ty,
                        impl_ty: impl_header_ty,
                    }
                    .into(),
                );
            }
        }

        // Const value bodies are type-checked by the body analysis pass
        // (`check_impl_trait_const_bodies`), which surfaces a value/declared-type
        // mismatch as a plain `TypeMismatch`, same as a top-level `const`.

        diags
    }

    /// Diagnostics for associated consts with recursive definitions
    /// (`const C: u32 = Self::C`, or cycles through other consts).
    ///
    /// On concrete impls every const is forced and must reach a concrete
    /// value: recursion either surfaces as a `RecursiveConst` evaluation
    /// error (through the eval-query cycle recovery) or "evaluates" to a
    /// symbolic self-reference (the salsa cycle in `evaluate_const_ty`
    /// recovers with the unevaluated form). On generic impls a
    /// param-dependent const legitimately stays abstract, so recursion is
    /// instead detected by walking the abstract form's resolution chain.
    pub fn diags_assoc_const_evaluability(
        self,
        db: &'db dyn HirAnalysisDb,
    ) -> Vec<TyDiagCollection<'db>> {
        use ty::assoc_const::AssocConstUse;
        use ty::const_ty::{
            ConstTyData, const_body_resolution_reenters, const_ty_from_assoc_const_use,
        };
        use ty::diagnostics::ImplDiag;

        // Recursion is user-written; expanded impls are compiler output.
        if !matches!(self.origin(db), crate::span::HirOrigin::Raw(_)) {
            return Vec::new();
        }
        let Some(implementor) = lower_impl_trait(db, self) else {
            return Vec::new();
        };
        let trait_hir = implementor.trait_def(db);
        let inst = implementor.trait_inst(db);
        let scope = self.scope();
        let assumptions = constraints_for(db, self.into());

        let mut diags = Vec::new();
        for trait_const in trait_hir.assoc_consts(db) {
            let Some(name) = trait_const.name(db) else {
                continue;
            };
            let assoc = AssocConstUse::new(scope, assumptions, inst, name);
            let Some(const_ty) = const_ty_from_assoc_const_use(db, assoc) else {
                continue;
            };
            let declared_ty = trait_const
                .ty_binder(db)
                .map(|binder| binder.instantiate(db, inst.args(db)));
            let evaluated = const_ty.evaluate(db, declared_ty);
            if matches!(
                evaluated.data(db),
                ConstTyData::Value(..) | ConstTyData::Description(..)
            ) {
                continue;
            }
            if evaluated.ty(db).has_invalid(db) {
                // Other invalid causes are reported by the body/header
                // checks; recursion surfacing as an eval error is this
                // diagnostic's job.
                if !matches!(
                    evaluated.ty(db).invalid_cause(db),
                    Some(ty::ty_def::InvalidCause::ConstEvalRecursiveConst { .. })
                ) {
                    continue;
                }
            } else {
                // A non-evaluated, non-invalid result is only recursion when
                // the const-ref resolution chain actually loops back to this
                // body. Anything else — generic-impl deferral, ambiguous or
                // otherwise erroneous references — is the body checks' job.
                let ConstTyData::UnEvaluated {
                    body: start_body,
                    ty: Some(start_ty),
                    capture,
                    ..
                } = const_ty.data(db)
                else {
                    continue;
                };
                if start_ty.has_invalid(db)
                    || !const_body_resolution_reenters(db, *start_body, *start_ty, capture)
                {
                    continue;
                }
            }
            let primary = match self.const_(db, name) {
                Some(impl_const) => impl_const.span().name().into(),
                None => self.span().ty().into(),
            };
            diags.push(
                ImplDiag::RecursiveAssocConst {
                    primary,
                    const_name: name,
                }
                .into(),
            );
        }
        diags
    }

    /// Diagnostics for associated type bounds on implemented assoc types.
    pub fn diags_assoc_types_bounds(
        self,
        db: &'db dyn HirAnalysisDb,
    ) -> Vec<TyDiagCollection<'db>> {
        let mut diags = Vec::new();
        let Some(implementor) = lower_impl_trait(db, self) else {
            return diags;
        };
        let trait_args = implementor.trait_(db).args(db);
        let assumptions = param_env(db, self.into());

        for assoc in implementor.assoc_type_views(db) {
            let Some(name) = assoc.name(db) else { continue };
            if self.types(db).iter().any(|def| {
                def.name.to_opt() == Some(name)
                    && def.type_ref.to_opt().is_some_and(|hir_ty| {
                        written_type_bounds(db, self.into()).is_ill_formed(hir_ty)
                    })
            }) {
                continue;
            }

            for (bound_inst, source) in assoc.bound_pairs(db) {
                let bound_inst = Binder::bind(implementor.trait_def(db).into(), bound_inst)
                    .instantiate(db, trait_args);
                use ty::trait_resolution::{GoalSatisfiability, TraitSolveCx, is_goal_satisfiable};
                if let GoalSatisfiability::UnSat(_) = is_goal_satisfiable(
                    db,
                    TraitSolveCx::new(db, self.scope()).with_assumptions(assumptions),
                    bound_inst,
                ) {
                    let assoc_ty_span = self
                        .associated_type_span(db, name)
                        .map_or_else(|| self.span().ty().into(), |s| s.ty().into());

                    diags.push(
                        TraitConstraintDiag::TraitBoundNotSat {
                            span: assoc_ty_span,
                            primary_goal: bound_inst,
                            unsat_subgoal: None,
                            required_by: Some(source.into()),
                        }
                        .into(),
                    );
                }
            }
        }
        diags
    }

    /// Diagnostics for trait-ref WF and satisfiability for this impl-trait.
    pub fn diags_trait_ref_and_wf(self, db: &'db dyn HirAnalysisDb) -> Vec<TyDiagCollection<'db>> {
        use ty::trait_lower::lower_impl_trait;
        use ty::trait_resolution::{
            self, GoalSatisfiability, check_trait_requirements, explicit_trait_ref_arg_count,
        };

        let mut diags = Vec::new();
        let Some(implementor) = lower_impl_trait(db, self) else {
            return diags;
        };
        let trait_inst = implementor.trait_(db);
        let trait_def = implementor.trait_def(db);

        let solve_cx = trait_resolution::TraitSolveCx::new(db, self.scope())
            .with_assumptions(param_env(db, self.into()));

        let explicit_args = self
            .hir_trait_ref(db)
            .to_opt()
            .map_or(0, |tr| explicit_trait_ref_arg_count(db, tr));
        if let Some(diag) = check_trait_requirements(db, solve_cx, trait_inst, explicit_args).diag(
            db,
            self.span().trait_ref().into(),
            true,
        ) {
            diags.push(diag);
            return diags;
        }

        let is_satisfied = |goal, span: DynLazySpan<'db>, out: &mut Vec<_>| {
            if ty::disposal::is_disposal_goal(db, goal) {
                // Only declared assumptions are in scope here. A candidate
                // Copy or Drop implementation cannot prove its own premise.
                out.extend(disposal_requirement(
                    db,
                    self.scope(),
                    param_env(db, self.into()),
                    goal.self_ty(db),
                    span,
                ));
                return;
            }
            match trait_resolution::is_goal_satisfiable(db, solve_cx, goal) {
                GoalSatisfiability::Satisfied(_) | GoalSatisfiability::ContainsInvalid => {}
                GoalSatisfiability::PendingDependency(_)
                | GoalSatisfiability::NeedsConfirmation { .. } => {}
                GoalSatisfiability::UnSat(_) => {
                    out.push(
                        TraitConstraintDiag::TraitBoundNotSat {
                            span,
                            primary_goal: goal,
                            unsat_subgoal: None,
                            required_by: None,
                        }
                        .into(),
                    );
                }
            }
        };

        let target_ty_span: DynLazySpan<'db> = self.span().ty().into();
        for super_trait in trait_def.super_traits(db) {
            let super_trait = super_trait.instantiate(db, trait_inst.args(db));
            is_satisfied(super_trait, target_ty_span.clone(), &mut diags)
        }

        diags
    }

    /// Diagnostics for implemented associated types' WF and invalid types.
    pub fn diags_assoc_types_wf(self, db: &'db dyn HirAnalysisDb) -> Vec<TyDiagCollection<'db>> {
        self.assoc_types(db)
            .flat_map(|view| view.diags(db))
            .collect()
    }

    pub fn diags_divergent_assoc_types(
        self,
        db: &'db dyn HirAnalysisDb,
    ) -> Vec<TyDiagCollection<'db>> {
        let mut seen = FxHashSet::default();
        let mut out = Vec::new();
        for view in self.assoc_types(db) {
            let Some(name) = view.name(db) else {
                continue;
            };
            if seen.insert(name) && impl_assoc_ty_diverges(db, self, name) {
                out.push(TyLowerDiag::TypeNormalizationLimit(view.span().ty().into()).into());
            }
        }
        out
    }
}

impl<'db> Diagnosable<'db> for ImplAssocTypeView<'db> {
    type Diagnostic = TyDiagCollection<'db>;

    fn diags(self, db: &'db dyn HirAnalysisDb) -> Vec<Self::Diagnostic> {
        self.ty_diags(db)
    }
}

impl<'db> Diagnosable<'db> for Struct<'db> {
    type Diagnostic = TyDiagCollection<'db>;

    fn diags(self, db: &'db dyn HirAnalysisDb) -> Vec<Self::Diagnostic> {
        let mut out = Vec::new();

        out.extend(check_duplicate_names(
            FieldParent::Struct(self).fields(db).map(|v| v.name(db)),
            |idxs| TyLowerDiag::DuplicateFieldName(FieldParent::Struct(self), idxs).into(),
        ));

        for v in FieldParent::Struct(self).fields(db) {
            out.extend(v.diags(db));
        }

        for pred in WhereClauseOwner::Struct(self).clause(db).predicates(db) {
            out.extend(pred.diags(db));
        }

        out.extend(GenericParamOwner::Struct(self).diags(db));
        out
    }
}

impl<'db> VariantView<'db> {
    /// Diagnostics for tuple-variant element types: star-kind and non-const checks.
    /// Returns an empty list if this is not a tuple variant.
    pub fn diags_tuple_elems_wf(self, db: &'db dyn HirAnalysisDb) -> Vec<TyDiagCollection<'db>> {
        use crate::hir_def::types::TypeKind as HirTyKind;
        use name_resolution::{PathRes, resolve_path};
        use ty::ty_lower::lower_hir_ty;

        let mut out = Vec::new();
        let VariantKind::Tuple(tuple_id) = self.kind(db) else {
            return out;
        };

        let enum_ = self.owner;
        let var = EnumVariant::new(enum_, self.idx);
        let scope = var.scope();
        let assumptions = constraints_for(db, enum_.into());

        for (elem_idx, p) in tuple_id.data(db).iter().enumerate() {
            let Some(hir_ty) = p.to_opt() else {
                continue;
            };

            let span = self.span().tuple_type().elem_ty(elem_idx);

            // For non-const subjects, surface name-resolution/path-domain errors first.
            let is_const_path = match hir_ty.data(db) {
                HirTyKind::Path(path) => {
                    if let Some(path) = path.to_opt() {
                        matches!(
                            resolve_path(db, path, scope, assumptions, true),
                            Ok(PathRes::Const(..))
                        )
                    } else {
                        false
                    }
                }
                _ => false,
            };

            if !is_const_path {
                let errors = check_written_ty(
                    db,
                    scope,
                    hir_ty,
                    span.clone(),
                    assumptions,
                    ConstBodyLowering::Eager,
                );
                if !errors.is_empty() {
                    out.extend(errors);
                    continue;
                }
            }

            let ty = lower_hir_ty(db, hir_ty, scope, assumptions);
            if ty.has_invalid(db) {
                continue;
            }
            if ty.is_const_ty(db) {
                out.push(
                    TyLowerDiag::NormalTypeExpected {
                        span: span.clone().into(),
                        given: ty,
                    }
                    .into(),
                );
                continue;
            }
            if !ty.is_star_kind(db) {
                out.push(TyLowerDiag::ExpectedStarKind(span.clone().into()).into());
                continue;
            }
            if ty.is_view(db) {
                out.push(
                    TyLowerDiag::ViewTypeMode {
                        span: span.clone().into(),
                        ty,
                        mode: "a field",
                    }
                    .into(),
                );
                continue;
            }
            let normalized_ty = ty::normalize::normalize_ty(
                db,
                ty,
                self.owner.scope(),
                constraints_for(db, self.owner.into()),
            );
            let shape = normalized_ty.runtime_shape(db, assumptions);
            use crate::analysis::ty::adt_def::RuntimeShape;
            if shape == RuntimeShape::LimitExceeded {
                out.push(
                    TyLowerDiag::CompileTimeOnlyType {
                        shape,
                        span: span.clone().into(),
                        ty: normalized_ty,
                        position: "a field",
                    }
                    .into(),
                );
                continue;
            }
            if normalized_ty.contains_root_only_provider(db) {
                out.push(
                    TyLowerDiag::RootEffectTypeInValuePosition {
                        span: span.clone().into(),
                        ty: normalized_ty,
                        position: "a field",
                    }
                    .into(),
                );
                continue;
            }
            if normalized_ty.contains_denied_primitive(db, Some(self.owner.scope())) {
                out.push(
                    TyLowerDiag::GpuU64RequiresCapability {
                        span: span.clone().into(),
                    }
                    .into(),
                );
                continue;
            }
        }

        out
    }
}

impl<'db> Diagnosable<'db> for FieldView<'db> {
    type Diagnostic = TyDiagCollection<'db>;

    fn diags(self, db: &'db dyn HirAnalysisDb) -> Vec<Self::Diagnostic> {
        self.ty_diags(db)
    }
}

impl<'db> Diagnosable<'db> for Enum<'db> {
    type Diagnostic = TyDiagCollection<'db>;

    fn diags(self, db: &'db dyn HirAnalysisDb) -> Vec<Self::Diagnostic> {
        let mut out = Vec::new();

        out.extend(check_duplicate_names(
            self.variants(db).map(|v| v.name(db)),
            |idxs| TyLowerDiag::DuplicateVariantName(self, idxs).into(),
        ));

        for v in self.variants(db) {
            if matches!(v.kind(db), VariantKind::Record(_)) {
                out.extend(check_duplicate_names(
                    v.fields(db).map(|f| f.name(db)),
                    |idxs| {
                        TyLowerDiag::DuplicateFieldName(
                            FieldParent::Variant(EnumVariant::new(self, v.idx)),
                            idxs,
                        )
                        .into()
                    },
                ));
                for f in v.fields(db) {
                    out.extend(f.diags(db));
                }
            } else if matches!(v.kind(db), VariantKind::Tuple(_)) {
                out.extend(v.diags_tuple_elems_wf(db));
            }
        }

        for pred in WhereClauseOwner::Enum(self).clause(db).predicates(db) {
            out.extend(pred.diags(db));
        }

        out.extend(GenericParamOwner::Enum(self).diags(db));
        out
    }
}

/// State outlives a call. Neither a reset nor an uninitialized read can
/// implement the protocol of an owned value which requires settlement.
fn disposal_requirement<'db>(
    db: &'db dyn HirAnalysisDb,
    scope: ScopeId<'db>,
    assumptions: PredicateListId<'db>,
    ty: TyId<'db>,
    span: DynLazySpan<'db>,
) -> Option<TyDiagCollection<'db>> {
    if ty.has_invalid(db) {
        return None;
    }
    let status = ty::disposal::ty_discard_status(db, scope, assumptions, ty);
    if !status.may_be_linear() {
        return None;
    }
    if let Some(reason) = status.interruption() {
        return Some(TyLowerDiag::UnprovenDisposal { span, ty, reason }.into());
    }
    let marker = ty::ownership::marker(db, scope)?;
    Some(
        TraitConstraintDiag::TraitBoundNotSat {
            span,
            primary_goal: ty::trait_def::TraitInstId::new_simple(db, marker, vec![ty]),
            unsat_subgoal: None,
            required_by: None,
        }
        .into(),
    )
}

impl<'db> Diagnosable<'db> for Contract<'db> {
    type Diagnostic = TyDiagCollection<'db>;

    fn diags(self, db: &'db dyn HirAnalysisDb) -> Vec<Self::Diagnostic> {
        let mut out = Vec::new();
        out.extend(check_duplicate_names(
            FieldParent::Contract(self).fields(db).map(|v| v.name(db)),
            |idxs| TyLowerDiag::DuplicateFieldName(FieldParent::Contract(self), idxs).into(),
        ));
        for v in FieldParent::Contract(self).fields(db) {
            let field_diags = v.diags(db);
            if !field_diags.is_empty() || v.ty_is_ill_formed(db) {
                out.extend(field_diags);
                continue;
            }
            let ty = v.ty(db);
            // A by-value cycle already has a declaration error. There is
            // no finite storage value whose components could be checked.
            if ty
                .adt_def(db)
                .is_some_and(|adt| adt.recursive_cycle(db).is_some())
            {
                continue;
            }
            out.extend(disposal_requirement(
                db,
                self.scope(),
                PredicateListId::empty_list(db),
                ty,
                v.ty_span(),
            ));
        }
        out
    }
}

impl<'db> Diagnosable<'db> for AdtRef<'db> {
    type Diagnostic = TyDiagCollection<'db>;

    fn diags(self, db: &'db dyn HirAnalysisDb) -> Vec<Self::Diagnostic> {
        match self {
            AdtRef::Struct(s) => s.diags(db),
            AdtRef::Enum(e) => e.diags(db),
        }
    }
}

impl crate::hir_def::KindBound {
    /// Parameter bounds and where clauses check names in the same scope as lowering.
    pub(crate) fn bound_diag<'db>(
        &self,
        db: &'db dyn HirAnalysisDb,
        scope: ScopeId<'db>,
        ty: TyId<'db>,
        span: DynLazySpan<'db>,
    ) -> Option<TyDiagCollection<'db>> {
        let (bound, missing) = ty::ty_lower::resolve_kind_bound(db, scope, self);
        if let Some(name) = missing {
            return Some(
                TyLowerDiag::KindParam {
                    span,
                    name,
                    issue: KindParamIssue::Unbound,
                }
                .into(),
            );
        }
        if ty.kind(db).does_match(&bound) {
            return None;
        }
        Some(TyLowerDiag::InconsistentKindBound { span, ty, bound }.into())
    }
}

impl<'db> GenericParamOwner<'db> {
    pub fn diags_params_defined_in_parent(
        self,
        db: &'db dyn HirAnalysisDb,
    ) -> impl Iterator<Item = TyDiagCollection<'db>> + 'db {
        self.params(db).filter_map(|param| {
            param
                .diag_param_defined_in_parent(db)
                .map(TyDiagCollection::from)
        })
    }

    pub fn diags_check_duplicate_names(
        self,
        db: &'db dyn HirAnalysisDb,
    ) -> impl Iterator<Item = TyDiagCollection<'db>> + 'db {
        let params_iter = self.params(db).map(|v| v.name().to_opt());
        check_duplicate_names(params_iter, |idxs| {
            TyDiagCollection::from(TyLowerDiag::DuplicateGenericParamName(self, idxs))
        })
        .into_iter()
    }

    pub fn diags_non_trailing_defaults(
        self,
        db: &'db dyn HirAnalysisDb,
    ) -> Vec<TyDiagCollection<'db>> {
        let mut out = Vec::new();
        let mut default_idxs = Vec::new();
        for view in self.params(db) {
            if view.param.has_default() {
                default_idxs.push(view.idx);
            } else if !default_idxs.is_empty() {
                for &idx in &default_idxs {
                    let span = self.param_view(db, idx).span();
                    out.push(TyLowerDiag::NonTrailingDefaultGenericParam(span).into());
                }
                break;
            }
        }
        out
    }

    pub fn diags_const_param_types(self, db: &'db dyn HirAnalysisDb) -> Vec<TyDiagCollection<'db>> {
        self.diags_const_param_types_in(db, self.params(db))
    }

    pub(crate) fn diags_const_param_types_in(
        self,
        db: &'db dyn HirAnalysisDb,
        params: impl IntoIterator<Item = GenericParamView<'db>>,
    ) -> Vec<TyDiagCollection<'db>> {
        use ty::ty_def::{InvalidCause, TyData};

        let mut out = Vec::new();
        let param_set = ty::ty_lower::collect_generic_params(db, self);
        for view in params {
            let GenericParam::Const(c) = view.param else {
                continue;
            };
            let Some(hir_ty) = c.ty.to_opt() else {
                continue;
            };
            let span = view.span().into_const_param().ty();
            let errors = check_written_ty(
                db,
                self.scope(),
                hir_ty,
                span.clone(),
                generic_param_owner_assumptions(db, self.scope()),
                ConstBodyLowering::Eager,
            );
            if !errors.is_empty() {
                out.extend(errors);
                continue;
            }
            // A part whose bounds don't hold is reported with the item's
            // written types, before what the type is: a projection whose impl
            // doesn't apply stays unresolved, and no parameter has that type.
            if written_type_bounds(db, self.into()).is_ill_formed(hir_ty) {
                continue;
            }
            if let Some(ty) = param_set.param_by_original_idx(db, view.idx) {
                let cause_opt = match ty.data(db) {
                    TyData::Invalid(cause) => Some(cause.clone()),
                    TyData::ConstTy(ct) => match ct.ty(db).data(db) {
                        TyData::Invalid(cause) => Some(cause.clone()),
                        _ if ty::normalize::normalize_ty(
                            db,
                            ct.ty(db),
                            self.scope(),
                            generic_param_owner_assumptions(db, self.scope()),
                        )
                        .contains_denied_primitive(db, Some(self.scope())) =>
                        {
                            out.push(
                                TyLowerDiag::GpuU64RequiresCapability {
                                    span: span.clone().into(),
                                }
                                .into(),
                            );
                            None
                        }
                        _ => None,
                    },
                    _ => None,
                };
                if let Some(cause) = cause_opt {
                    match cause {
                        InvalidCause::InvalidConstParamTy => {
                            out.push(TyLowerDiag::InvalidConstParamTy(span.into()).into());
                        }
                        InvalidCause::RecursiveConstParamTy => {
                            out.push(TyLowerDiag::RecursiveConstParamTy(span.into()).into());
                        }
                        InvalidCause::ConstTyExpected { expected } => {
                            out.push(
                                TyLowerDiag::ConstTyExpected {
                                    span: span.into(),
                                    expected,
                                }
                                .into(),
                            );
                        }
                        InvalidCause::ConstTyMismatch { expected, given } => {
                            out.push(const_ty_mismatch_diag(span.into(), expected, given));
                        }
                        cause => {
                            if let Some(diag) =
                                emit_invalid_ty_error(db, TyId::invalid(db, cause), span.into())
                            {
                                out.push(diag);
                            }
                        }
                    }
                }
            }
        }
        out
    }

    pub fn diags_default_forward_refs(
        self,
        db: &'db dyn HirAnalysisDb,
    ) -> Vec<TyDiagCollection<'db>> {
        let mut out = Vec::new();
        for view in self.params(db) {
            for &j in default_dependencies(db, self, view.idx)
                .iter()
                .filter(|&&j| j >= view.idx)
            {
                if let Some(name) = self.param_view(db, j).param.name().to_opt() {
                    let span = view.span();
                    out.push(TyLowerDiag::GenericDefaultForwardRef { span, name }.into());
                }
            }
        }

        out
    }

    pub fn diags_kind_bounds(self, db: &'db dyn HirAnalysisDb) -> Vec<TyDiagCollection<'db>> {
        let mut out = Vec::new();
        let param_set = ty::ty_lower::collect_generic_params(db, self);

        for view in self.params(db) {
            let GenericParam::Type(tp) = view.param else {
                continue;
            };
            let Some(ty) = param_set.param_by_original_idx(db, view.idx) else {
                continue;
            };
            for (i, bound) in tp.bounds.iter().enumerate() {
                if let TypeBound::Kind(Partial::Present(kb)) = bound {
                    let span = view.span().into_type_param().bounds().bound(i).kind_bound();
                    out.extend(kb.bound_diag(db, self.scope(), ty, span.into()));
                }
            }
        }

        out
    }

    pub fn diags_trait_bounds(self, db: &'db dyn HirAnalysisDb) -> Vec<TyDiagCollection<'db>> {
        use ty::trait_lower;
        use ty::trait_resolution::{check_trait_requirements, explicit_trait_ref_arg_count};

        let mut out = Vec::new();
        let param_set = ty::ty_lower::collect_generic_params(db, self);
        let scope = self.scope();
        let assumptions = header_constraints_for(db, self.into());

        for view in self.params(db) {
            let GenericParam::Type(tp) = view.param else {
                continue;
            };
            let Some(subject) = param_set.param_by_original_idx(db, view.idx) else {
                continue;
            };

            for (i, bound) in tp.bounds.iter().enumerate() {
                let TypeBound::Trait(tr, mode) = bound else {
                    continue;
                };
                let bound_span = view.span().into_type_param().bounds().bound(i);
                if *mode == ModeMarker::MaybeMut
                    && !matches!(
                        self,
                        GenericParamOwner::Func(_)
                            | GenericParamOwner::Impl(_)
                            | GenericParamOwner::ImplTrait(_)
                    )
                {
                    out.push(TyLowerDiag::MaybeMutBound(bound_span.clone().into()).into());
                }
                let span = bound_span.trait_bound();
                out.extend(trait_ref_arg_diags(
                    db,
                    *tr,
                    span.clone(),
                    scope,
                    assumptions,
                ));
                match trait_lower::lower_trait_ref(db, subject, *tr, scope, assumptions, None) {
                    // A bound gives an associated shape no mode.
                    Ok(inst) if ty::shape::names_shape_without_mode(db, &inst) => {
                        out.push(TyLowerDiag::ShapeWithoutMode(span.into()).into());
                    }
                    Ok(inst) => {
                        out.extend(self_defined_assoc_ty_diags(
                            db,
                            inst,
                            span.clone().into(),
                            scope,
                            param_env(db, self.into()),
                        ));
                        if inst.self_ty(db).contains_assoc_ty_of_param(db) {
                            continue;
                        }

                        out.extend(
                            check_trait_requirements(
                                db,
                                ty::trait_resolution::TraitSolveCx::new(db, scope)
                                    .with_assumptions(param_env(db, self.into())),
                                inst,
                                explicit_trait_ref_arg_count(db, *tr),
                            )
                            .diag(db, span.into(), false),
                        );
                    }
                    Err(error) => {
                        out.extend(trait_bound_lowering_diag(
                            db,
                            *tr,
                            span,
                            error,
                            "trait bound",
                        ));
                    }
                }
            }
        }

        out
    }
}

impl<'db> GenericParamView<'db> {
    pub fn diag_param_defined_in_parent(
        self,
        db: &'db dyn HirAnalysisDb,
    ) -> Option<TyLowerDiag<'db>> {
        use crate::analysis::name_resolution::{PathRes, resolve_path};
        use crate::analysis::ty::trait_resolution::PredicateListId;

        let name = self.param.name().to_opt()?;
        let parent_scope = self.owner.scope().parent_item(db)?.scope();
        let path = PathId::from_ident(db, name);
        let span = self.span();

        match resolve_path(
            db,
            path,
            parent_scope,
            PredicateListId::empty_list(db),
            false,
        ) {
            Ok(r @ PathRes::Ty(ty)) if ty.is_param(db) => {
                Some(TyLowerDiag::GenericParamAlreadyDefinedInParent {
                    span,
                    conflict_with: r.name_span(db).unwrap(),
                    name,
                })
            }
            _ => None,
        }
    }
}

impl<'db> GenericParamOwner<'db> {
    fn diags_kind_params(self, db: &'db dyn HirAnalysisDb) -> Vec<TyDiagCollection<'db>> {
        use rustc_hash::FxHashSet;

        let mut out = Vec::new();
        let params_list = self.params_list(db);
        let kind_params = params_list.kind_params(db);
        if kind_params.is_empty() {
            return out;
        }
        let allowed_owner = matches!(
            self,
            GenericParamOwner::Trait(_) | GenericParamOwner::ImplTrait(_)
        );
        let ordinary_names: FxHashSet<_> = params_list
            .data(db)
            .iter()
            .filter_map(|p| p.name().to_opt())
            .collect();
        let mut seen_names = FxHashSet::default();
        let param_set = crate::analysis::ty::ty_lower::collect_generic_params(db, self);
        let offset = param_set.offset_to_explicit_params_position(db);
        let mut header_uses = FxHashSet::default();
        for param in &param_set.params(db)[offset..] {
            param.kind(db).collect_kind_params(&mut header_uses);
        }

        for (ord, kp) in kind_params.iter().enumerate() {
            let span: DynLazySpan<'db> = self.params_span().param(kp.ast_idx(ord)).into();
            if !allowed_owner || kp.ordinary_before != 0 {
                out.push(TyLowerDiag::KindBoundNotAllowed(span).into());
                continue;
            }
            let Some(name) = kp.name.to_opt() else {
                continue;
            };
            let kind_param = crate::analysis::ty::ty_def::KindParam {
                scope: self.scope(),
                idx: ord,
                name,
            };
            let issue = match name.data(db).as_str() {
                "Constraint" | "shape" | "const" | "kind" | "Self" => KindParamIssue::Reserved,
                _ if !seen_names.insert(name) => KindParamIssue::Duplicate,
                _ if ordinary_names.contains(&name) => KindParamIssue::ConflictsWithParam,
                _ if !header_uses.contains(&kind_param) => KindParamIssue::Unused,
                _ => continue,
            };
            out.push(TyLowerDiag::KindParam { span, name, issue }.into());
        }
        if let GenericParamOwner::Trait(t) = self {
            let mut self_uses = FxHashSet::default();
            t.self_param(db)
                .kind(db)
                .collect_kind_params(&mut self_uses);
            for (ord, kp) in kind_params.iter().enumerate() {
                if let Some(name) = kp.name.to_opt() {
                    let kind_param = crate::analysis::ty::ty_def::KindParam {
                        scope: self.scope(),
                        idx: ord,
                        name,
                    };
                    if self_uses.contains(&kind_param) {
                        let span: DynLazySpan<'db> =
                            self.params_span().param(kp.ast_idx(ord)).into();
                        out.push(TyLowerDiag::KindBoundNotAllowed(span).into());
                    }
                }
            }
        }
        out
    }
}

/// Check opt-outs on the owning declaration. Inline and where-clause
/// spellings for the same binder form one list. An opt-out can never erase
/// a contract on an inherited parameter or on a projection.
fn check_disposal_bounds<'db>(
    db: &'db dyn HirAnalysisDb,
    owner: GenericParamOwner<'db>,
) -> Vec<TyDiagCollection<'db>> {
    use ty::ownership::{is_marker_ref, marker};
    use ty::ty_def::Kind;

    type Written<'db> = Vec<(&'db TypeBound<'db>, DynLazySpan<'db>)>;
    let mut diags = Vec::new();
    let mut check = |bounds: Written<'db>, eligible: bool, super_traits: Option<Trait<'db>>| {
        if !bounds
            .iter()
            .any(|(b, _)| matches!(b, TypeBound::Relaxed(_)))
        {
            return;
        }
        let is_marker =
            |r| marker(db, owner.scope()).is_some_and(|m| is_marker_ref(db, owner.scope(), r, m));
        let positive = bounds
            .iter()
            .any(|(bound, _)| matches!(bound, TypeBound::Trait(r, _) if is_marker(*r)))
            || super_traits
                .is_some_and(|t| t.super_trait_refs(db).any(|tr| is_marker(tr.trait_ref(db))));
        for (bound, span) in bounds {
            let TypeBound::Relaxed(r) = bound else {
                continue;
            };
            let reason = if !eligible {
                "a default can only be relaxed on a proper type parameter declared here"
            } else if !is_marker(*r) {
                "only the core marker `?Droppable` can relax a default"
            } else if positive {
                "`Droppable` and `?Droppable` cannot be written on the same binder"
            } else {
                continue;
            };
            diags.push(TyLowerDiag::InvalidOwnershipBound { span, reason }.into());
        }
    };

    let param_set = ty::ty_lower::collect_generic_params(db, owner);
    let mut predicates = FxHashMap::<usize, Written<'db>>::default();
    let mut self_bounds = Written::new();
    if let Some(clause) = owner.where_clause_owner() {
        for pred in clause.clause(db).predicates(db) {
            let bounds = pred
                .hir_pred(db)
                .bounds
                .iter()
                .enumerate()
                .map(|(i, b)| (b, pred.span().bounds().bound(i).into()));
            if pred.is_self_subject(db) {
                self_bounds.extend(bounds);
            } else if let Some(index) = pred.param_original_index(db) {
                predicates.entry(index).or_default().extend(bounds);
            } else {
                check(bounds.collect(), false, None);
            }
        }
    }
    for view in owner.params(db) {
        let GenericParam::Type(param) = view.param else {
            continue;
        };
        let mut bounds = predicates.remove(&view.idx).unwrap_or_default();
        bounds.extend(
            param
                .bounds
                .iter()
                .enumerate()
                .map(|(i, b)| (b, view.span().into_type_param().bounds().bound(i).into())),
        );
        let eligible = param_set
            .param_by_original_idx(db, view.idx)
            .is_some_and(|ty| matches!(ty.kind(db), Kind::Star));
        check(bounds, eligible, None);
    }
    for bounds in predicates.into_values() {
        check(bounds, false, None);
    }
    if let GenericParamOwner::Trait(t) = owner {
        check(
            self_bounds,
            matches!(t.self_param(db).kind(db), Kind::Star),
            Some(t),
        );
        for assoc in t.assoc_types(db) {
            let raw = assoc.bounds_raw(db);
            let eligible = matches!(
                ty::ty_lower::lower_kind_in_bounds(raw).unwrap_or(Kind::Star),
                Kind::Star
            );
            let bounds = raw
                .iter()
                .enumerate()
                .map(|(i, b)| (b, assoc.span().bounds().bound(i).into()))
                .collect();
            check(bounds, eligible, None);
        }
    } else {
        check(self_bounds, false, None);
    }
    diags
}

impl<'db> Diagnosable<'db> for GenericParamOwner<'db> {
    type Diagnostic = TyDiagCollection<'db>;

    fn diags(self, db: &'db dyn HirAnalysisDb) -> Vec<Self::Diagnostic> {
        let mut out = Vec::new();
        out.extend(self.diags_check_duplicate_names(db));
        out.extend(self.diags_const_param_types(db));
        out.extend(self.diags_params_defined_in_parent(db));
        out.extend(self.diags_kind_params(db));
        out.extend(self.diags_kind_bounds(db));
        out.extend(self.diags_trait_bounds(db));
        out.extend(check_disposal_bounds(db, self));
        out.extend(self.diags_non_trailing_defaults(db));
        out.extend(self.diags_default_forward_refs(db));
        out.extend(type_default_diags(db, self));
        out
    }
}

/// Whether C can pass a `ty`. An invalid type reports elsewhere, and a generic
/// one is checked when codegen lowers its instance.
fn has_c_form<'db>(db: &'db dyn HirAnalysisDb, ty: TyId<'db>) -> bool {
    ty.has_invalid(db) || ty.has_param(db) || ty == TyId::unit(db) || is_c_scalar(db, ty)
}

/// Whether C passes `ty` as one integer register or stack slot: a 32- or
/// 64-bit integer or a raw pointer.
pub(crate) fn is_c_scalar<'db>(db: &'db dyn HirAnalysisDb, ty: TyId<'db>) -> bool {
    ty.as_ptr(db).is_some()
        || matches!(
            ty.as_prim(db),
            Some(
                PrimTy::I32
                    | PrimTy::U32
                    | PrimTy::I64
                    | PrimTy::U64
                    | PrimTy::Isize
                    | PrimTy::Usize
            )
        )
}

impl<'db> Diagnosable<'db> for Func<'db> {
    type Diagnostic = TyDiagCollection<'db>;

    fn diags(self, db: &'db dyn HirAnalysisDb) -> Vec<Self::Diagnostic> {
        let mut out = Vec::new();
        out.extend(self.diags_const_fn(db));
        out.extend(self.diags_parameters(db));
        out.extend(self.diags_param_types(db));
        out.extend(self.diags_return(db));
        out.extend(self.diags_effects(db));
        out.extend(self.diags_export(db));
        out.extend(self.diags_foreign_compile_time_types(db));
        out.extend(self.diags_native_signature(db));
        out.extend(self.diags_variadic(db));
        out.extend(self.diags_view_types(db));
        out.extend(self.diags_state_only_types(db));
        out.extend(self.diags_root_effect_types(db));

        for pred in WhereClauseOwner::Func(self).clause(db).predicates(db) {
            out.extend(pred.diags(db));
        }

        // Method conflict check only for inherent impls
        if let Some(crate::hir_def::scope_graph::ScopeId::Item(ItemKind::Impl(impl_))) =
            self.scope().parent(db)
            && let Some(func_def) = self.as_callable(db)
            && let Some(self_ty) = impl_.admissible_inherent_impl_ty(db)
        {
            let view = self.top_mod(db).ingot_view(db);
            for cand in probe_method(
                db,
                view,
                MethodProbe {
                    receiver: self_ty,
                    assumptions: param_env(db, impl_.into()),
                },
                self.scope(),
                func_def.name(db).expect("impl methods have names"),
            ) {
                if cand.def != func_def {
                    out.push(
                        ty::diagnostics::ImplDiag::ConflictMethodImpl {
                            primary: func_def,
                            conflict_with: cand.def,
                        }
                        .into(),
                    );
                    break;
                }
            }
        }

        out.extend(GenericParamOwner::Func(self).diags(db));
        out
    }
}

impl<'db> Diagnosable<'db> for Trait<'db> {
    type Diagnostic = TyDiagCollection<'db>;

    fn diags(self, db: &'db dyn HirAnalysisDb) -> Vec<Self::Diagnostic> {
        let mut out = Vec::new();
        let assumptions = constraints_for(db, self.into());
        for assoc in self.assoc_consts(db) {
            if let Some(hir_ty) = assoc.hir_ty(db) {
                let ty_diags = check_written_ty(
                    db,
                    self.scope(),
                    hir_ty,
                    assoc.span().ty(),
                    assumptions,
                    ConstBodyLowering::Eager,
                );
                if !ty_diags.is_empty() {
                    out.extend(ty_diags);
                } else if let Some(ty) = assoc.ty(db) {
                    let normalized = ty::normalize::normalize_ty(db, ty, self.scope(), assumptions);
                    out.extend(ty::ty_check::const_type_diag(
                        db,
                        assoc.span().ty().into(),
                        normalized,
                    ));
                }
            }
        }
        out.extend(self.diags_duplicate_members(db));
        out.extend(self.diags_assoc_defaults(db));
        out.extend(self.diags_access_defaults(db));
        out.extend(self.diags_assoc_type_bounds(db));
        out.extend(self.diags_super_traits(db));

        for pred in WhereClauseOwner::Trait(self).clause(db).predicates(db) {
            out.extend(pred.diags(db));
        }

        out.extend(GenericParamOwner::Trait(self).diags(db));
        out
    }
}

impl<'db> Diagnosable<'db> for Impl<'db> {
    type Diagnostic = TyDiagCollection<'db>;

    fn diags(self, db: &'db dyn HirAnalysisDb) -> Vec<Self::Diagnostic> {
        let mut out = self.diags_preconditions(db);
        out.extend(self.diags_assoc_consts(db));
        for pred in WhereClauseOwner::Impl(self).clause(db).predicates(db) {
            out.extend(pred.diags(db));
        }
        out.extend(GenericParamOwner::Impl(self).diags(db));
        out
    }
}

impl<'db> Diagnosable<'db> for ImplTrait<'db> {
    type Diagnostic = TyDiagCollection<'db>;

    fn diags(self, db: &'db dyn HirAnalysisDb) -> Vec<Self::Diagnostic> {
        let mut out = self.diags_header_trait_ref_args(db);
        let is_pending_derive = self.is_pending_derive(db);

        // Early path/domain/WF checks; bail out on impl-body follow-ups on error,
        // while still checking where-clauses and generic parameters.
        let (implementor_opt, validity_diags) = self.diags_implementor_validity(db);
        out.extend(validity_diags);
        if let Some(implementor) = implementor_opt {
            if !ty::scope_allows_all_primitives(db, self.scope())
                && ty::normalize::normalize_ty(
                    db,
                    implementor.self_ty(db),
                    self.scope(),
                    constraints_for(db, self.into()),
                )
                .contains_denied_primitive(db, Some(self.scope()))
            {
                out.push(
                    TyLowerDiag::GpuU64RequiresCapability {
                        span: self.span().ty().into(),
                    }
                    .into(),
                );
            }
            out.extend(self.diags_blanket_copy(db, implementor));
            out.extend(self.diags_view_copy(db, implementor));
            out.extend(self.diags_state_only_copy(db, implementor));
            out.extend(self.diags_drop(db, implementor));
            out.extend(self.diags_compiler_implemented_trait(db, implementor));
            out.extend(self.diags_unsafe_impl(db, implementor));
            if !is_pending_derive {
                // The effects of a `drop` are diagnosed as such, not as bounds the
                // trait's method lacks.
                match self.drop_with_effects(db, implementor) {
                    Some(func) => out.push(
                        ty::diagnostics::ImplDiag::DropEffects {
                            primary: func.span().effects().into(),
                        }
                        .into(),
                    ),
                    None => out.extend(implementor.diags_method_conformance(db)),
                }
                out.extend(self.diags_copy_fields(db, implementor));
                out.extend(self.diags_pin(db, implementor));
                out.extend(self.diags_trait_ref_and_wf(db));
                out.extend(self.diags_assoc_types_wf(db));
                out.extend(self.diags_assoc_types(db));
                out.extend(self.diags_super_trait_shapes(db, implementor));
                out.extend(self.diags_access_items(db));
                out.extend(self.diags_assoc_types_bounds(db));
                out.extend(self.diags_missing_assoc_consts(db));
                out.extend(self.diags_assoc_consts(db));
                out.extend(self.diags_assoc_const_evaluability(db));
            }
        } else if !is_pending_derive && lower_impl_trait_header(db, self).is_some() {
            // Even when header validation fails, a registered impl can still
            // mark projections as divergent and suppress use-site limit errors;
            // report any divergent associated types here so the error is never
            // lost.
            out.extend(self.diags_divergent_assoc_types(db));
        }
        for pred in WhereClauseOwner::ImplTrait(self).clause(db).predicates(db) {
            out.extend(pred.diags(db));
        }
        if !is_pending_derive {
            out.extend(self.diags_duplicate_members(db));
        }
        out.extend(GenericParamOwner::ImplTrait(self).diags(db));
        out
    }
}

fn diags_duplicate_names<'db>(
    items: impl IntoIterator<Item = (IdentId<'db>, DynLazySpan<'db>)>,
    out: &mut Vec<TyDiagCollection<'db>>,
) {
    let mut seen: FxHashMap<IdentId<'db>, DynLazySpan<'db>> = FxHashMap::default();
    for (name, span) in items {
        if let Some(first) = seen.get(&name) {
            out.push(
                TraitLowerDiag::DuplicateMember {
                    primary: span,
                    conflict_with: first.clone(),
                    name,
                }
                .into(),
            );
        } else {
            seen.insert(name, span);
        }
    }
}
