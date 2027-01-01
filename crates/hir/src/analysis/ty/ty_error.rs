use crate::{
    hir_def::{
        AssocTypeGenericArg, GenericArg, GenericArgListId, IdentId, ItemKind, Partial, PathId,
        PathKind, Trait, TraitRefId, TypeId, TypeKind, TypeMode, scope_graph::ScopeId,
    },
    span::{
        params::{LazyGenericArgListSpan, LazyGenericArgSpan},
        path::LazyPathSpan,
        types::LazyTySpan,
    },
    visitor::{
        Visitor, VisitorCtxt, prelude::DynLazySpan, walk_body, walk_generic_arg, walk_path,
        walk_type,
    },
};
use rustc_hash::FxHashSet;

use crate::analysis::{
    HirAnalysisDb,
    name_resolution::{
        ExpectedPathKind, FamilyTraitHead, FamilyTraitHeadResolution, NameResKind, PathRes,
        PathResError, PathResErrorKind, diagnostics::PathResDiag, resolve_family_trait_head,
        resolve_path_with_minter, resolve_path_with_observer_and_minter,
        resolve_trait_path_definition, resolve_trait_path_with_observer_and_minter,
        resolve_type_path_definition, segment_visibility_error, trait_arg_path_diag,
    },
    ty::visitor::{TyVisitor, walk_ty},
};

use super::{
    const_ty::{ConstBodyLowering, ConstTyData, LoweringContext, ty_is_fully_ground},
    diagnostics::{ImplDiag, RevealedBy, TyDiagCollection, TyLowerDiag},
    family_fault::{
        FamilyFault, FaultSite, family_faults, first_invalid_const_param,
        first_non_plain_const_param, refused_family_params,
    },
    generic_defaults::tuple_as_shape,
    normalize::normalize_ty,
    shape::{
        check_param_product, check_shape_value, lower_shape_list, lower_shape_value, mentions_mode,
    },
    trait_lower::TraitArgError,
    trait_resolution::PredicateListId,
    ty_def::{InvalidCause, Kind, ShapeMode, TyBase, TyData, TyId},
    ty_lower::{lower_hir_ty_in_mode, lower_kind_in_bounds, lower_opt_const_body, lower_type_arg},
};
use crate::core::semantic::mut_grant;
use crate::visitor::prelude::LazyTraitRefSpan;

/// The generic arguments written on `path`'s last segment, with their spans.
pub(crate) fn path_generic_args<'db>(
    db: &'db dyn HirAnalysisDb,
    path: PathId<'db>,
    path_span: LazyPathSpan<'db>,
) -> impl Iterator<Item = (&'db GenericArg<'db>, LazyGenericArgSpan<'db>)> {
    let spans = path_span.segment(path.segment_index(db)).generic_args();
    path.generic_args(db)
        .data(db)
        .iter()
        .enumerate()
        .map(move |(idx, arg)| (arg, spans.clone().arg(idx)))
}

/// Diagnostics for the types a trait reference writes as generic arguments,
/// each at its own span, and for a trait (or a module on its path) that is
/// not visible from `scope`. The reference's own checks cover the
/// well-formedness of the arguments it lowers.
pub(crate) fn trait_ref_arg_diags<'db>(
    db: &'db dyn HirAnalysisDb,
    tr: TraitRefId<'db>,
    span: LazyTraitRefSpan<'db>,
    scope: ScopeId<'db>,
    assumptions: PredicateListId<'db>,
) -> Vec<TyDiagCollection<'db>> {
    tr.path(db).to_opt().map_or_else(Vec::new, |path| {
        let mut diags: Vec<_> =
            trait_path_visibility_diag(db, path, span.clone().path(), scope, assumptions)
                .into_iter()
                .collect();
        diags.extend(path_arg_diags(
            db,
            path,
            span.clone().path(),
            scope,
            assumptions,
            &LoweringContext::new(),
        ));
        diags.extend(path_arg_target_diags(
            db,
            path,
            span.path(),
            scope,
            assumptions,
            "a trait bound argument",
        ));
        diags
    })
}

/// Retain the written arguments that may disappear when a signature alias
/// expands. The enclosing function supplies their substitution at each use.
#[salsa::tracked(returns(ref))]
pub(crate) fn written_signature_args<'db>(
    db: &'db dyn HirAnalysisDb,
    func: crate::hir_def::Func<'db>,
) -> Vec<(TyId<'db>, DynLazySpan<'db>)> {
    struct Arguments<'db> {
        db: &'db dyn HirAnalysisDb,
        assumptions: PredicateListId<'db>,
        types: Vec<(TyId<'db>, DynLazySpan<'db>)>,
    }

    impl<'db> Visitor<'db> for Arguments<'db> {
        fn visit_ty(&mut self, ctxt: &mut VisitorCtxt<'db, LazyTySpan<'db>>, hir: TypeId<'db>) {
            let ty = super::ty_lower::lower_hir_ty(self.db, hir, ctxt.scope(), self.assumptions);
            if !matches!(ty.base_ty(self.db).data(self.db), TyData::AssocTy(_)) {
                walk_type(self, ctxt, hir);
            }
        }

        fn visit_generic_arg(
            &mut self,
            ctxt: &mut VisitorCtxt<'db, LazyGenericArgSpan<'db>>,
            arg: &GenericArg<'db>,
        ) {
            let hir = match arg {
                GenericArg::Type(arg) => arg.ty.to_opt(),
                GenericArg::AssocType(arg) => arg.ty.to_opt(),
                GenericArg::Mode(_)
                | GenericArg::Const(_)
                | GenericArg::Kind(_)
                | GenericArg::Infer => None,
            };
            if let Some(hir) = hir
                && let Some(span) = ctxt.span()
            {
                let ty =
                    super::ty_lower::lower_hir_ty(self.db, hir, ctxt.scope(), self.assumptions);
                if !ty.has_invalid(self.db) {
                    self.types.push((ty, span.into()));
                }
                walk_generic_arg(self, ctxt, arg);
            }
        }

        // Each body owns its own written types and substitution.
        fn visit_body(
            &mut self,
            _: &mut VisitorCtxt<'db, crate::core::span::item::LazyBodySpan<'db>>,
            _: crate::hir_def::Body<'db>,
        ) {
        }
    }

    let mut visitor = Arguments {
        db,
        assumptions: func.assumptions(db),
        types: Vec::new(),
    };
    crate::visitor::walk_func(
        &mut visitor,
        &mut VisitorCtxt::new(db, func.scope(), func.span()),
        func,
    );
    visitor.types
}

fn path_arg_target_diags<'db>(
    db: &'db dyn HirAnalysisDb,
    path: PathId<'db>,
    span: LazyPathSpan<'db>,
    scope: ScopeId<'db>,
    assumptions: PredicateListId<'db>,
    position: &'static str,
) -> Vec<TyDiagCollection<'db>> {
    let mut diags = Vec::new();
    if !super::ingot_exempt_from_target_prim_gate(scope.ingot(db).kind(db)) {
        for (arg, arg_span) in path_generic_args(db, path, span) {
            let hir_ty = match arg {
                GenericArg::Type(t) => t.ty.to_opt(),
                GenericArg::AssocType(a) => a.ty.to_opt(),
                _ => None,
            };
            let Some(hir_ty) = hir_ty else {
                continue;
            };
            let ty = super::normalize::normalize_ty(
                db,
                super::ty_lower::lower_hir_ty(db, hir_ty, scope, assumptions),
                scope,
                assumptions,
            );
            if ty.has_invalid(db) {
                continue;
            }
            if ty.contains_root_only_provider(db) {
                diags.push(
                    TyLowerDiag::RootEffectTypeInValuePosition {
                        span: arg_span.into(),
                        ty,
                        position,
                    }
                    .into(),
                );
            } else if ty.contains_denied_primitive(db, Some(scope)) {
                diags.push(
                    TyLowerDiag::GpuU64RequiresCapability {
                        span: arg_span.into(),
                    }
                    .into(),
                );
            }
        }
    }
    diags
}

fn invisible_segment_diag<'db>(
    db: &'db dyn HirAnalysisDb,
    invisible: Option<(PathId<'db>, Option<DynLazySpan<'db>>)>,
    path_span: &LazyPathSpan<'db>,
) -> Option<TyDiagCollection<'db>> {
    let (p, deriv_span) = invisible?;
    let span = path_span.clone().segment(p.segment_index(db));
    Some(PathResDiag::invisible_segment(db, p, span, deriv_span).into())
}

fn expected_trait_diag<'db>(
    db: &'db dyn HirAnalysisDb,
    path: PathId<'db>,
    trait_ref_span: &LazyTraitRefSpan<'db>,
    res: &PathRes<'db>,
) -> TyDiagCollection<'db> {
    if let Some(ident) = path.ident(db).to_opt() {
        let seg_span = trait_ref_span.clone().name();
        PathResDiag::ExpectedTrait(seg_span.into(), ident, res.kind_name()).into()
    } else {
        let ident = IdentId::new(db, path.pretty_print(db));
        PathResDiag::ExpectedTrait(trait_ref_span.clone().path().into(), ident, res.kind_name())
            .into()
    }
}

fn duplicate_assoc_binding_diags<'db>(
    db: &'db dyn HirAnalysisDb,
    path: PathId<'db>,
    path_span: LazyPathSpan<'db>,
) -> Vec<TyDiagCollection<'db>> {
    let mut bound: Vec<(_, LazyGenericArgSpan<'db>)> = Vec::new();
    let mut duplicates = Vec::new();
    for (arg, span) in path_generic_args(db, path, path_span) {
        if let GenericArg::AssocType(binding) = arg
            && let Some(name) = binding.name.to_opt()
        {
            match bound.iter().find(|(key, _)| *key == (name, binding.mode)) {
                Some((_, first)) => duplicates.push(
                    TyLowerDiag::DuplicateAssocBinding {
                        span: span.into_assoc_type_arg().name().into(),
                        first: first.clone().into_assoc_type_arg().name().into(),
                        name,
                        mode: binding.mode,
                    }
                    .into(),
                ),
                None => bound.push(((name, binding.mode), span)),
            }
        }
    }
    duplicates
}

/// `2-0003` for the first segment of a trait path that is not visible from
/// `scope`. Trait-ref lowering resolves the path without a visibility check,
/// so every place that names a trait (an `impl` header, a bound, a
/// super-trait) reports it here; a private trait is otherwise usable from
/// anywhere, including one used as a seal. A path that does not resolve is
/// reported by lowering instead.
fn trait_path_visibility_diag<'db>(
    db: &'db dyn HirAnalysisDb,
    path: PathId<'db>,
    path_span: LazyPathSpan<'db>,
    scope: ScopeId<'db>,
    assumptions: PredicateListId<'db>,
) -> Option<TyDiagCollection<'db>> {
    let mut invisible = None;
    let resolved = resolve_trait_path_with_observer_and_minter(
        db,
        path,
        scope,
        assumptions,
        &mut |p: PathId<'db>, reso: &PathRes<'db>| {
            if invisible.is_none() && !reso.is_visible_from(db, scope) {
                invisible = Some((p, reso.name_span(db)));
            }
        },
        &LoweringContext::new(),
    );
    invisible_segment_diag(
        db,
        invisible.filter(|_| {
            resolved.is_ok()
                || matches!(
                    resolved,
                    Err(ref err) if matches!(err.kind, PathResErrorKind::PendingDependency(_))
                )
        }),
        &path_span,
    )
}

/// Diagnostics for the types `path`'s last segment writes as generic
/// arguments, each at its own span: a path in one that names no type as
/// resolving the trait path reports it, and otherwise what lowering the
/// argument finds, where a path may name a constant as in a type's generic
/// arguments. An associated-type binding reports any error at its own span.
pub(crate) fn path_arg_diags<'db>(
    db: &'db dyn HirAnalysisDb,
    path: PathId<'db>,
    path_span: LazyPathSpan<'db>,
    scope: ScopeId<'db>,
    assumptions: PredicateListId<'db>,
    lowering_cx: &LoweringContext<'db>,
) -> Vec<TyDiagCollection<'db>> {
    // A bound fixes each associated item, at each mode, once.
    let duplicates = duplicate_assoc_binding_diags(db, path, path_span.clone());
    path_generic_args(db, path, path_span.clone())
        .enumerate()
        .flat_map(|(idx, (arg, span))| {
            if let Some(diag) = trait_arg_path_diag(
                db,
                path,
                path_span.clone(),
                idx,
                scope,
                assumptions,
                lowering_cx,
            ) {
                return vec![diag];
            }
            match arg {
                GenericArg::Type(_) => {
                    let mut checker = WrittenTyChecker {
                        db,
                        assumptions,
                        lowering_cx,
                        diags: Vec::new(),
                        effect_key: None,
                        needs_unresolved_effect: false,
                        walking_untyped_const: false,
                    };
                    checker.visit_generic_arg(&mut VisitorCtxt::new(db, scope, span), arg);
                    checker.diags
                }
                GenericArg::AssocType(binding) => {
                    let Some(ty) = binding.ty.to_opt() else {
                        return Vec::new();
                    };
                    let span = span.into_assoc_type_arg();
                    let decl = binding.name.to_opt().and_then(|name| {
                        resolve_trait_path_definition(db, path, scope)?.assoc_ty(db, name)
                    });
                    // An associated shape is bound to a shape at a mode, and
                    // nothing else is bound at one.
                    match (decl.is_some_and(|decl| decl.is_shape()), binding.mode) {
                        (true, Some(mode)) => {
                            // A bound names concrete modes, and at `ref` no
                            // access is `mut`.
                            let span = span.ty();
                            let diags = maybe_mut_parts(db, ty, span.clone());
                            if !diags.is_empty() {
                                return diags;
                            }
                            let mut diags = check_shape_value(
                                db,
                                ty,
                                scope,
                                span.clone(),
                                assumptions,
                                lowering_cx,
                            );
                            if mode != TypeMode::Mut {
                                let value =
                                    lower_shape_value(db, ty, scope, assumptions, lowering_cx)
                                        .at_shape_mode(db, ShapeMode::Ref)
                                        .as_shape_part(db);
                                diags.extend(binding.name.to_opt().zip(mut_grant(db, &value)).map(
                                    |(name, param)| {
                                        ImplDiag::ShapeGrantsMut {
                                            primary: span.into(),
                                            name,
                                            param,
                                            bound: true,
                                        }
                                        .into()
                                    },
                                ));
                            }
                            diags
                        }
                        (true, None) => {
                            vec![TyLowerDiag::ShapeWithoutMode(span.name().into()).into()]
                        }
                        (false, Some(_)) => {
                            vec![TyLowerDiag::ModeArgNotShape(span.generic_args().into()).into()]
                        }
                        (false, None) => {
                            let span = span.ty();
                            let diags = check_written_ty_with_cx(
                                db,
                                scope,
                                ty,
                                span.clone(),
                                assumptions,
                                lowering_cx,
                            );
                            // A type is of its declaration's kind: `*`, unless
                            // a bound gives another.
                            let expected = decl
                                .and_then(|decl| lower_kind_in_bounds(&decl.bounds))
                                .unwrap_or(Kind::Star);
                            let given = lower_hir_ty_in_mode(
                                db,
                                ty,
                                scope,
                                assumptions,
                                lowering_cx.const_bodies(),
                            );
                            if diags.is_empty()
                                && !given.has_invalid(db)
                                && !given.kind(db).does_match(&expected)
                            {
                                vec![
                                    TyLowerDiag::InvalidTypeArgKind {
                                        span: span.into(),
                                        expected: Some(expected),
                                        given,
                                    }
                                    .into(),
                                ]
                            } else {
                                diags
                            }
                        }
                    }
                }
                GenericArg::Const(_) => Vec::new(),
                GenericArg::Kind(_) => vec![TyLowerDiag::KindArgOutsideType(span.into()).into()],
                GenericArg::Mode(_) => vec![TyLowerDiag::ModeArgNotShape(span.into()).into()],
                GenericArg::Infer => vec![TyLowerDiag::InferArgOutsideCall(span.into()).into()],
            }
        })
        .chain(duplicates)
        .collect()
}

/// Which part of a written path this site owns. Expression paths report
/// their own resolution errors; an effect key is checked at its root.
#[derive(Clone, Copy)]
pub(crate) enum WrittenPath {
    Arguments { call: bool },
    EffectKey,
    UnresolvedEffectKey,
}

pub(crate) fn written_path_diags<'db>(
    db: &'db dyn HirAnalysisDb,
    path: PathId<'db>,
    path_span: LazyPathSpan<'db>,
    scope: ScopeId<'db>,
    assumptions: PredicateListId<'db>,
    mode: WrittenPath,
) -> Vec<TyDiagCollection<'db>> {
    check_written_path(db, path, path_span, scope, assumptions, mode).0
}

/// The written path diagnostics and whether an unresolved effect key still
/// needs its effect-list diagnostic alongside them.
pub(crate) fn check_written_path<'db>(
    db: &'db dyn HirAnalysisDb,
    path: PathId<'db>,
    path_span: LazyPathSpan<'db>,
    scope: ScopeId<'db>,
    assumptions: PredicateListId<'db>,
    mode: WrittenPath,
) -> (Vec<TyDiagCollection<'db>>, bool) {
    let lowering_cx = LoweringContext::new();
    let mut checker = WrittenTyChecker {
        db,
        assumptions,
        lowering_cx: &lowering_cx,
        diags: Vec::new(),
        effect_key: match mode {
            WrittenPath::Arguments { .. } => None,
            _ => Some(mode),
        },
        needs_unresolved_effect: false,
        walking_untyped_const: false,
    };
    match mode {
        WrittenPath::Arguments { call } => {
            checker.visit_path_args(path, path_span, scope, call);
        }
        _ => checker.visit_path(&mut VisitorCtxt::new(db, scope, path_span), path),
    };
    (checker.diags, checker.needs_unresolved_effect)
}

/// Diagnostics for the types written in `args`, a method call's generic
/// arguments, each at its own span, as a written type reports them. The
/// call infers a `_`.
pub(crate) fn generic_arg_list_diags<'db>(
    db: &'db dyn HirAnalysisDb,
    args: GenericArgListId<'db>,
    span: LazyGenericArgListSpan<'db>,
    scope: ScopeId<'db>,
    assumptions: PredicateListId<'db>,
) -> Vec<TyDiagCollection<'db>> {
    let lowering_cx = LoweringContext::new();
    let mut checker = WrittenTyChecker {
        db,
        assumptions,
        lowering_cx: &lowering_cx,
        diags: Vec::new(),
        effect_key: None,
        needs_unresolved_effect: false,
        walking_untyped_const: false,
    };
    for (idx, arg) in args.data(db).iter().enumerate() {
        if !matches!(arg, GenericArg::Infer) {
            checker.visit_generic_arg(&mut VisitorCtxt::new(db, scope, span.clone().arg(idx)), arg);
        }
    }
    checker.diags
}

/// The paths through tuple elements to every `mut?` part of a shape argument.
pub(crate) fn maybe_mut_part_positions<'db>(
    db: &'db dyn HirAnalysisDb,
    ty: TypeId<'db>,
) -> Vec<Vec<usize>> {
    match ty.data(db) {
        TypeKind::Mode(TypeMode::MaybeMut, _) => vec![Vec::new()],
        TypeKind::Tuple(elems) => elems
            .data(db)
            .iter()
            .enumerate()
            .filter_map(|(idx, elem)| Some((elem.to_opt()?, idx)))
            .flat_map(|(elem, idx)| {
                maybe_mut_part_positions(db, elem)
                    .into_iter()
                    .map(move |mut part| {
                        part.insert(0, idx);
                        part
                    })
            })
            .collect(),
        _ => Vec::new(),
    }
}

/// The parts of a shape argument written `mut?`, at any depth: a shape's
/// modes are concrete, and an argument names no mode `mut?` could take.
fn maybe_mut_parts<'db>(
    db: &'db dyn HirAnalysisDb,
    ty: TypeId<'db>,
    span: LazyTySpan<'db>,
) -> Vec<TyDiagCollection<'db>> {
    match ty.data(db) {
        TypeKind::Mode(TypeMode::MaybeMut, _) => {
            vec![TyLowerDiag::MaybeMutInShape(span.into()).into()]
        }
        TypeKind::Tuple(elems) => elems
            .data(db)
            .iter()
            .enumerate()
            .filter_map(|(idx, elem)| Some((elem.to_opt()?, idx)))
            .flat_map(|(elem, idx)| {
                maybe_mut_parts(db, elem, span.clone().into_tuple_type().elem_ty(idx))
            })
            .collect(),
        _ => Vec::new(),
    }
}

/// The errors in the type `hir_ty` written at `span`: each type it is made
/// of is checked where it is written, inner types first, and only if the
/// types in it have no error, so each problem is reported once, at the
/// innermost type that has it. A type is checked for a path or lowering
/// error, an invalid type, and a projection past the normalization limit.
/// Its bounds are not the site's to check: every written type's are checked
/// in one place (`written_type_bounds`, and the body finalizer for a
/// body's).
pub(crate) fn check_written_ty<'db>(
    db: &'db dyn HirAnalysisDb,
    scope: ScopeId<'db>,
    hir_ty: TypeId<'db>,
    span: LazyTySpan<'db>,
    assumptions: PredicateListId<'db>,
    const_bodies: ConstBodyLowering,
) -> Vec<TyDiagCollection<'db>> {
    check_written_ty_with_cx(
        db,
        scope,
        hir_ty,
        span,
        assumptions,
        &LoweringContext::for_const_bodies(const_bodies),
    )
}

/// Whether `diags` from `check_written_ty` contains any error other than
/// visibility (`PathResDiag::Invisible`). A visibility error leaves the denoted
/// type usable for subsequent checks; any other written-type error does not.
pub(crate) fn has_non_visibility_written_ty_error(diags: &[TyDiagCollection<'_>]) -> bool {
    diags
        .iter()
        .any(|diag| !matches!(diag, TyDiagCollection::PathRes(PathResDiag::Invisible(..))))
}

pub(crate) fn check_written_ty_with_cx<'db>(
    db: &'db dyn HirAnalysisDb,
    scope: ScopeId<'db>,
    hir_ty: TypeId<'db>,
    span: LazyTySpan<'db>,
    assumptions: PredicateListId<'db>,
    lowering_cx: &LoweringContext<'db>,
) -> Vec<TyDiagCollection<'db>> {
    let mut checker = WrittenTyChecker {
        db,
        assumptions,
        lowering_cx,
        diags: Vec::new(),
        effect_key: None,
        needs_unresolved_effect: false,
        walking_untyped_const: false,
    };
    checker.visit_ty(&mut VisitorCtxt::new(db, scope, span), hir_ty);
    checker.diags
}

struct WrittenTyChecker<'a, 'db> {
    db: &'db dyn HirAnalysisDb,
    assumptions: PredicateListId<'db>,
    lowering_cx: &'a LoweringContext<'db>,
    diags: Vec<TyDiagCollection<'db>>,
    effect_key: Option<WrittenPath>,
    needs_unresolved_effect: bool,
    walking_untyped_const: bool,
}

impl<'db> WrittenTyChecker<'_, 'db> {
    fn visit_written_type(
        &mut self,
        ctxt: &mut VisitorCtxt<'db, LazyTySpan<'db>>,
        hir_ty: TypeId<'db>,
    ) {
        #[cfg(test)]
        WRITTEN_TY_VISITS.with(|count| count.set(count.get() + 1));

        if let TypeKind::TraitFamily(reference) = hir_ty.data(self.db) {
            self.visit_trait_family(ctxt, *reference);
            return;
        }

        let ty = lower_hir_ty_in_mode(
            self.db,
            hir_ty,
            ctxt.scope(),
            self.assumptions,
            self.lowering_cx.const_bodies(),
        );

        // Type expressions have no separate body check. Preserve name errors
        // from inference before reporting a generic CTFE failure.
        if let TypeKind::Expr(Partial::Present(body), _) = hir_ty.data(self.db)
            && matches!(
                ty.invalid_cause(self.db),
                Some(InvalidCause::ConstEvalUnsupported { .. })
            )
        {
            use super::{
                diagnostics::FuncBodyDiag,
                ty_check::{BodyOwner, infer_body},
            };
            let expected = super::ty_lower::infer_type_expr_expected_ty(self.db, *body);
            let (diags, _) = infer_body(
                self.db,
                BodyOwner::AnonConstBody {
                    body: *body,
                    expected,
                },
            );
            let before = self.diags.len();
            self.diags
                .extend(diags.iter().filter_map(|diag| match diag {
                    FuncBodyDiag::NameRes(path)
                    | FuncBodyDiag::Ty(TyDiagCollection::PathRes(path)) => {
                        Some(path.clone().into())
                    }
                    _ => None,
                }));
            if self.diags.len() > before {
                return;
            }
        }

        // This will report errors with nested types that are fundamental to the nested type,
        // but will not catch cases where the nested type is fine on its own, but incompatible
        // with the current type we're visiting. An invalid nested type makes the current type
        // invalid too, so it's only reported here if no nested type reported an error; the
        // downside of this is that the diag's span will be too wide (it'll be the span of the
        // current type, not the nested type).
        let errors_before = self.diags.len();
        // If the semantic type is a const type, don't traverse the underlying HIR type
        // structure as a normal type. Const expressions inside types are validated via
        // const-ty lowering/evaluation, and walking their HIR representation as a type
        // produces spurious "expected type" diagnostics for paths like `SALT`.
        if !ty.is_const_ty(self.db) {
            walk_type(self, ctxt, hir_ty);
        }
        if has_non_visibility_written_ty_error(&self.diags[errors_before..]) {
            return;
        }

        let span: DynLazySpan<'db> = ctxt.span().unwrap().into();
        match ty.data(self.db) {
            TyData::TyApp(base, _) if matches!(base.data(self.db), TyData::Invalid(..)) => {
                let TyData::Invalid(cause) = base.data(self.db) else {
                    unreachable!()
                };
                self.push_opt_diag(diag_from_invalid_cause(span.clone(), cause));
            }
            TyData::Invalid(cause) => {
                self.push_opt_diag(diag_from_invalid_cause(span.clone(), cause))
            }
            _ => {
                // The span of a diag found here will cover the current type, not the nested
                // type. For example:
                //   Foo<true>
                //   ^^^^^^^^^ expected `u32`, but `bool` is given
                // (ideally this would only underline `true`).
                //
                // We could match other TyId structures manually to refine the spans
                // for common error cases.
                if ty.has_invalid(self.db) {
                    self.push_opt_diag(emit_invalid_ty_error(self.db, ty, span.clone()))
                }
            }
        }

        // A type is checked further only when nothing inside it failed beyond visibility.
        if ty.has_invalid(self.db)
            || has_non_visibility_written_ty_error(&self.diags[errors_before..])
        {
            return;
        }
        if ty.has_projection(self.db)
            && first_invalid_ty_cause(
                self.db,
                normalize_ty(self.db, ty, ctxt.scope(), self.assumptions),
            ) == Some(InvalidCause::TypeNormalizationLimit)
        {
            self.diags
                .push(TyLowerDiag::TypeNormalizationLimit(span).into());
        }
    }

    fn push_opt_diag(&mut self, diag: Option<TyDiagCollection<'db>>) {
        if let Some(diag) = diag {
            self.diags.push(diag)
        }
    }

    /// Visits what `path`'s segments write. A trait's arguments are checked as
    /// a trait reference's are, since a binding's value depends on what it binds.
    /// With `call`, the last segment's arguments are a call's, which infers a
    /// `_`. Returns whether the last segment produced an argument diagnostic.
    fn visit_path_args(
        &mut self,
        path: PathId<'db>,
        path_span: LazyPathSpan<'db>,
        scope: ScopeId<'db>,
        call: bool,
    ) -> bool {
        self.visit_path_args_in(path, path_span, scope, call, false)
    }

    fn visit_path_args_in(
        &mut self,
        path: PathId<'db>,
        path_span: LazyPathSpan<'db>,
        scope: ScopeId<'db>,
        call: bool,
        family_ancestor: bool,
    ) -> bool {
        let db = self.db;
        if let Some(parent) = path.parent(db) {
            self.visit_path_args_in(parent, path_span.clone(), scope, false, family_ancestor);
        }
        let before = self.diags.len();
        if path.generic_args(db).is_given(db)
            && let Some(NameResKind::Scope(ScopeId::Item(ItemKind::Trait(_)))) =
                resolve_type_path_definition(db, path, scope)
        {
            self.diags.extend(path_arg_diags(
                db,
                path,
                path_span,
                scope,
                self.assumptions,
                self.lowering_cx,
            ));
            return self.diags.len() != before;
        }
        if let PathKind::QualifiedType { type_, trait_ } = path.kind(db) {
            let span = path_span
                .clone()
                .segment(path.segment_index(db))
                .qualified_type();
            self.visit_ty(&mut VisitorCtxt::new(db, scope, span.clone().ty()), type_);
            self.visit_trait_ref(
                &mut VisitorCtxt::new(db, scope, span.trait_qualifier()),
                trait_,
            );
        }
        if let PathKind::Type(type_) = path.kind(db) {
            let span = path_span.clone().segment(path.segment_index(db)).ty();
            self.visit_ty(&mut VisitorCtxt::new(db, scope, span), type_);
        }
        for (arg, span) in path_generic_args(db, path, path_span) {
            if family_ancestor && matches!(arg, GenericArg::AssocType(_)) {
                walk_generic_arg(self, &mut VisitorCtxt::new(db, scope, span), arg);
            } else if !(call && matches!(arg, GenericArg::Infer)) {
                self.visit_generic_arg(&mut VisitorCtxt::new(db, scope, span), arg);
            }
        }
        self.diags.len() != before
    }

    /// Checks a written trait family `trait Path<..>` in a single pass.
    ///
    /// Head resolution, visibility, structural family faults, ancestor path
    /// arguments, and final-segment slots and bindings each run unconditionally,
    /// reusing the ordinary path, shape, and argument checkers.
    #[inline(never)]
    fn visit_trait_family(
        &mut self,
        ctxt: &mut VisitorCtxt<'db, LazyTySpan<'db>>,
        reference: Partial<TraitRefId<'db>>,
    ) {
        let db = self.db;
        let Some(path) = reference.to_opt().and_then(|r| r.path(db).to_opt()) else {
            return;
        };
        let scope = ctxt.scope();
        let ty_span = ctxt.span().unwrap();
        let trait_ref_span = ty_span.clone().into_trait_family_type().trait_ref();
        let path_span = trait_ref_span.clone().path();

        let FamilyTraitHeadResolution {
            head,
            invisible,
            applications,
            blocked_member,
        } = resolve_family_trait_head(db, path, scope, self.assumptions, self.lowering_cx);

        self.push_opt_diag(invisible_segment_diag(db, invisible, &path_span));
        for fault in applications {
            let segment = path_span.clone().segment(fault.segment.segment_index(db));
            let span: DynLazySpan<'db> = match fault.argument {
                Some(index) => segment.generic_args().arg(index).into(),
                None if fault.segment.generic_args(db).is_given(db) => {
                    segment.generic_args().into()
                }
                None => segment.ident().into(),
            };
            self.push_opt_diag(diag_from_invalid_cause(span, &fault.cause));
        }

        let resolved_trait = match head {
            Ok(FamilyTraitHead::Trait(trait_)) => {
                let faults = family_faults(db, trait_, path, |_, ty| {
                    Some(lower_shape_value(
                        db,
                        ty,
                        scope,
                        self.assumptions,
                        self.lowering_cx,
                    ))
                });
                for fault in faults {
                    self.diags.push(fault.diag(|site| {
                        family_fault_span(db, path, &ty_span, path_span.clone(), site)
                    }));
                }
                Some(trait_)
            }
            Ok(FamilyTraitHead::NonTrait(res)) => {
                self.diags
                    .push(expected_trait_diag(db, path, &trait_ref_span, &res));
                None
            }
            Err(err) => {
                if !blocked_member {
                    self.push_family_path_error(
                        err,
                        path,
                        path_span.clone(),
                        ExpectedPathKind::Trait,
                    );
                }
                None
            }
        };

        if let Some(parent) = path.parent(db) {
            self.visit_path_args_in(parent, path_span.clone(), scope, false, true);
        }

        if let Some(trait_) = resolved_trait {
            let params = (first_non_plain_const_param(db, trait_).is_none()
                && first_invalid_const_param(db, trait_).is_none())
            .then(|| trait_.original_params(db));
            let refused = params.is_none().then(|| {
                refused_family_params(db, trait_, path, scope, self.assumptions, self.lowering_cx)
            });
            let mut matcher = super::ty_def::KindMatcher::default();
            let kind_map: super::ty_def::KindSubst<'db> = super::ty_lower::owner_kind_params(
                db,
                crate::hir_def::GenericParamOwner::Trait(trait_),
            )
            .into_iter()
            .map(|kp| (kp, matcher.fresh_var()))
            .collect();
            let mut slot_idx = 0usize;
            for (arg, arg_span) in path_generic_args(db, path, path_span) {
                match arg {
                    GenericArg::Infer | GenericArg::Mode(_) | GenericArg::Kind(_) => slot_idx += 1,
                    GenericArg::Type(_) | GenericArg::Const(_) => {
                        let param = match params {
                            Some(params) => params
                                .get(slot_idx)
                                .map(|&formal| (formal, formal.const_ty_ty(db))),
                            None => refused
                                .as_ref()
                                .and_then(|params| params.get(slot_idx))
                                .and_then(Option::as_ref)
                                .map(|param| (param.formal, param.expected)),
                        };
                        slot_idx += 1;
                        if matches!(arg, GenericArg::Const(_))
                            && param.is_none_or(|(formal, expected)| {
                                formal.is_const_ty(db) && expected.is_none()
                            })
                        {
                            self.visit_untyped_const_arg(arg, arg_span, scope);
                        } else {
                            self.check_family_slot_arg(
                                arg,
                                arg_span,
                                scope,
                                param,
                                &kind_map,
                                &mut matcher,
                            );
                        }
                    }
                    GenericArg::AssocType(binding) => {
                        self.check_family_assoc_binding(
                            binding,
                            arg_span,
                            scope,
                            Some(trait_),
                            false,
                        );
                    }
                }
            }
        } else {
            let lexical_trait = resolve_trait_path_definition(db, path, scope);
            self.diags
                .extend(duplicate_assoc_binding_diags(db, path, path_span.clone()));
            for (arg, arg_span) in path_generic_args(db, path, path_span) {
                match arg {
                    GenericArg::Type(_) => {
                        self.visit_generic_arg(&mut VisitorCtxt::new(db, scope, arg_span), arg);
                    }
                    GenericArg::AssocType(binding) => {
                        self.check_family_assoc_binding(
                            binding,
                            arg_span,
                            scope,
                            lexical_trait,
                            true,
                        );
                    }
                    GenericArg::Const(_) => self.visit_untyped_const_arg(arg, arg_span, scope),
                    GenericArg::Mode(_) => self
                        .diags
                        .push(TyLowerDiag::ModeArgNotShape(arg_span.into()).into()),
                    GenericArg::Infer => self
                        .diags
                        .push(TyLowerDiag::InferArgOutsideCall(arg_span.into()).into()),
                    GenericArg::Kind(_) => self
                        .diags
                        .push(TyLowerDiag::KindArgOutsideType(arg_span.into()).into()),
                }
            }
        }
    }

    fn push_family_path_error(
        &mut self,
        err: PathResError<'db>,
        path: PathId<'db>,
        path_span: LazyPathSpan<'db>,
        expected: ExpectedPathKind,
    ) {
        let db = self.db;
        match &err.kind {
            // Ancestor segment argument, binding, and qualified-type errors are
            // reported by `visit_path_args(parent)` at their exact inner spans.
            PathResErrorKind::AssocArgKindMismatch { .. }
            | PathResErrorKind::TraitGenericArgType { .. }
            | PathResErrorKind::QualifiedTypeType(_)
            | PathResErrorKind::QualifiedTypeTrait(_)
                if err.failed_at != path => {}
            _ => {
                self.push_opt_diag(err.into_diag(db, path, path_span, expected));
            }
        }
    }

    fn visit_untyped_const_arg(
        &mut self,
        arg: &GenericArg<'db>,
        span: LazyGenericArgSpan<'db>,
        scope: ScopeId<'db>,
    ) {
        let outer = std::mem::replace(&mut self.walking_untyped_const, true);
        walk_generic_arg(self, &mut VisitorCtxt::new(self.db, scope, span), arg);
        self.walking_untyped_const = outer;
    }

    fn check_family_slot_arg(
        &mut self,
        arg: &GenericArg<'db>,
        arg_span: LazyGenericArgSpan<'db>,
        scope: ScopeId<'db>,
        param: Option<(TyId<'db>, Option<TyId<'db>>)>,
        kind_map: &super::ty_def::KindSubst<'db>,
        matcher: &mut super::ty_def::KindMatcher<'db>,
    ) {
        let db = self.db;
        let arg_ty = match arg {
            GenericArg::Type(type_arg) => {
                let Some(hir_ty) = type_arg.ty.to_opt() else {
                    return;
                };
                if let Some(shape_ty) =
                    lower_shape_list(db, hir_ty, scope, self.assumptions, self.lowering_cx)
                {
                    // `family_faults` already reported any `mut?` parts.
                    let ty_span = arg_span.clone().into_type_arg().ty();
                    self.diags.extend(check_param_product(
                        db,
                        hir_ty,
                        scope,
                        ty_span,
                        self.assumptions,
                        self.lowering_cx,
                    ));
                    shape_ty
                } else {
                    self.visit_generic_arg(&mut VisitorCtxt::new(db, scope, arg_span.clone()), arg);
                    lower_type_arg(db, type_arg.ty, scope, self.assumptions, self.lowering_cx)
                }
            }
            GenericArg::Const(const_arg) => TyId::const_ty(
                db,
                lower_opt_const_body(
                    db,
                    const_arg.value,
                    scope,
                    self.assumptions,
                    self.lowering_cx,
                ),
            ),
            _ => return,
        };

        let Some((formal, expected)) = param else {
            return;
        };

        if formal.is_const_ty(db) {
            let Some(const_ty) = expected else { return };
            if !(const_ty.is_integral(db)
                || const_ty.is_bool(db)
                || const_ty.is_unit_variant_only_enum(db))
            {
                return;
            }
            if arg_ty.is_const_ty(db) {
                if let Err(cause) = arg_ty.check_const_arg(db, Some(const_ty)) {
                    self.push_opt_diag(diag_from_invalid_cause(arg_span.into(), &cause));
                }
            } else if !matches!(arg_ty.data(db), TyData::Invalid(_)) {
                self.diags.push(
                    TyLowerDiag::ConstTyExpected {
                        span: arg_span.into(),
                        expected: const_ty,
                    }
                    .into(),
                );
            }
            return;
        }

        if arg_ty.is_const_ty(db) {
            self.diags.push(
                TyLowerDiag::NormalTypeExpected {
                    span: arg_span.into(),
                    given: arg_ty,
                }
                .into(),
            );
            return;
        }

        let pattern = formal.kind(db).subst_kind_params(kind_map);
        let expected = matcher.resolve(&pattern);
        let shaped = tuple_as_shape(db, formal.kind(db), arg_ty);
        if matches!(
            matcher.unify(&pattern, shaped.kind(db)),
            Err(super::ty_def::KindUnifyError::Mismatch)
        ) {
            self.diags.push(
                TyLowerDiag::InvalidTypeArgKind {
                    span: arg_span.into(),
                    expected: Some(expected),
                    given: shaped,
                }
                .into(),
            );
        }
    }

    fn check_family_assoc_binding(
        &mut self,
        binding: &AssocTypeGenericArg<'db>,
        arg_span: LazyGenericArgSpan<'db>,
        scope: ScopeId<'db>,
        trait_: Option<Trait<'db>>,
        report_binding_faults: bool,
    ) {
        let db = self.db;
        let Some(ty) = binding.ty.to_opt() else {
            return;
        };
        let assoc_span = arg_span.into_assoc_type_arg();
        let rhs_span = assoc_span.clone().ty();
        let decl = trait_.and_then(|t| binding.name.to_opt().and_then(|n| t.assoc_ty(db, n)));
        match (decl, binding.mode) {
            (Some(decl), Some(mode)) if decl.is_shape() => {
                if report_binding_faults {
                    self.diags.extend(maybe_mut_parts(db, ty, rhs_span.clone()));
                }
                self.diags.extend(check_shape_value(
                    db,
                    ty,
                    scope,
                    rhs_span.clone(),
                    self.assumptions,
                    self.lowering_cx,
                ));
                if report_binding_faults && mode != TypeMode::Mut {
                    let lowered =
                        lower_shape_value(db, ty, scope, self.assumptions, self.lowering_cx);
                    let value = lowered.at_shape_mode(db, ShapeMode::Ref).as_shape_part(db);
                    self.diags
                        .extend(binding.name.to_opt().zip(mut_grant(db, &value)).map(
                            |(name, param)| {
                                ImplDiag::ShapeGrantsMut {
                                    primary: rhs_span.clone().into(),
                                    name,
                                    param,
                                    bound: true,
                                }
                                .into()
                            },
                        ));
                }
            }
            (Some(decl), None) if decl.is_shape() => {
                if report_binding_faults {
                    self.diags
                        .push(TyLowerDiag::ShapeWithoutMode(assoc_span.name().into()).into());
                }
                self.check_family_binding_rhs(ty, None, rhs_span, scope);
            }
            (Some(_), Some(_)) => {
                if report_binding_faults {
                    self.diags.push(
                        TyLowerDiag::ModeArgNotShape(assoc_span.generic_args().into()).into(),
                    );
                }
                self.check_family_binding_rhs(ty, None, rhs_span, scope);
            }
            (Some(decl), None) => {
                let expected = lower_kind_in_bounds(&decl.bounds).unwrap_or(Kind::Star);
                self.check_family_binding_rhs(ty, Some(expected), rhs_span, scope);
            }
            (None, _) => {
                self.check_family_binding_rhs(ty, None, rhs_span, scope);
            }
        }
    }

    fn check_family_binding_rhs(
        &mut self,
        ty: TypeId<'db>,
        expected: Option<Kind<'db>>,
        span: LazyTySpan<'db>,
        scope: ScopeId<'db>,
    ) {
        let db = self.db;
        if expected.is_none() && mentions_mode(db, ty) {
            self.diags.extend(check_shape_value(
                db,
                ty,
                scope,
                span,
                self.assumptions,
                self.lowering_cx,
            ));
            return;
        }
        self.visit_ty(&mut VisitorCtxt::new(db, scope, span.clone()), ty);
        let given = lower_hir_ty_in_mode(
            db,
            ty,
            scope,
            self.assumptions,
            self.lowering_cx.const_bodies(),
        );
        if given.is_const_ty(db) {
            self.check_const_in_type_slot(ty, given, expected, span, scope);
        } else if let Some(expected) = expected
            && !expected.does_match(given.kind(db))
        {
            self.diags.push(
                TyLowerDiag::InvalidTypeArgKind {
                    span: span.into(),
                    expected: Some(expected),
                    given,
                }
                .into(),
            );
        }
    }

    fn check_const_in_type_slot(
        &mut self,
        hir_ty: TypeId<'db>,
        given: TyId<'db>,
        expected: Option<Kind<'db>>,
        span: LazyTySpan<'db>,
        scope: ScopeId<'db>,
    ) {
        if let TypeKind::Path(Partial::Present(path)) = hir_ty.data(self.db) {
            let path_span = span.clone().into_path_type().path();
            if !self.visit_type_path(*path, path_span, scope) {
                return;
            }
        }
        if matches!(
            given.data(self.db),
            TyData::ConstTy(c) if matches!(c.data(self.db), ConstTyData::Invalid(_))
        ) {
            return;
        }
        let diag = match expected {
            Some(expected) if !expected.does_match(given.kind(self.db)) => {
                TyLowerDiag::InvalidTypeArgKind {
                    span: span.into(),
                    expected: Some(expected),
                    given,
                }
                .into()
            }
            _ => TyLowerDiag::NormalTypeExpected {
                span: span.into(),
                given,
            }
            .into(),
        };
        self.diags.push(diag);
    }

    /// Visits `path` as a type path, returning `true` when it resolved to a
    /// type or type alias (including a const generic parameter or const alias).
    fn visit_type_path(
        &mut self,
        path: PathId<'db>,
        path_span: LazyPathSpan<'db>,
        scope: ScopeId<'db>,
    ) -> bool {
        // Only the root of an effect key can name a trait.
        let key_mode = self.effect_key.take();
        let effect_key = key_mode.is_some();
        let unresolved_key = matches!(key_mode, Some(WrittenPath::UnresolvedEffectKey));
        let mut invisible = None;
        let mut check_visibility =
            |path: PathId<'db>, reso: &mut PathRes<'db>, assoc_trait_nameable| {
                if invisible.is_none() {
                    invisible =
                        segment_visibility_error(self.db, path, reso, assoc_trait_nameable, scope);
                }
            };

        let resolved = resolve_path_with_observer_and_minter(
            self.db,
            path,
            scope,
            self.assumptions,
            false,
            &mut check_visibility,
            self.lowering_cx,
        );
        let res = match resolved {
            Ok(res) => res,

            // Written arguments that could be why the path failed report their
            // own errors, and what fails through them reports nothing more.
            Err(err) => {
                let before = self.diags.len();
                let independent = err.is_independent_of_args(self.db);
                let last_arg_error = (effect_key || !independent)
                    && self.visit_path_args(path, path_span.clone(), scope, false);
                if matches!(err.kind, PathResErrorKind::PendingDependency(_)) {
                    self.push_opt_diag(invisible_segment_diag(self.db, invisible, &path_span));
                    return false;
                }
                if unresolved_key {
                    match err.kind {
                        PathResErrorKind::NotFound { .. } => {
                            // The effect list historically substitutes a final
                            // segment's argument diagnostic for an unknown key.
                            // An earlier unknown name with no such diagnostic
                            // still needs the unresolved-key error.
                            self.needs_unresolved_effect = independent && !last_arg_error;
                        }
                        PathResErrorKind::TraitGenericArgType { .. }
                        | PathResErrorKind::AssocArgKindMismatch { .. } => {}
                        // The resolver's positional mismatches and the
                        // written binding diagnostics concern separate checks.
                        _ => {
                            self.push_opt_diag(err.into_diag(
                                self.db,
                                path,
                                path_span,
                                ExpectedPathKind::Trait,
                            ));
                        }
                    }
                    return false;
                }
                if !effect_key
                    && self.diags.len() == before
                    && let Some(diag) =
                        err.into_diag(self.db, path, path_span.clone(), ExpectedPathKind::Type)
                {
                    self.diags.push(diag);
                }
                return false;
            }
        };

        // Expansion can discard arguments that still require target access.
        if matches!(res, PathRes::TyAlias(..)) {
            self.diags.extend(path_arg_target_diags(
                self.db,
                path,
                path_span.clone(),
                scope,
                self.assumptions,
                "a type alias argument",
            ));
        }
        let is_type_res = matches!(res, PathRes::Ty(_) | PathRes::TyAlias(..));
        if !effect_key
            && !is_type_res
            && let Some(ident) = path.ident(self.db).to_opt()
        {
            let span = path_span.clone().segment(path.segment_index(self.db));
            self.diags
                .push(PathResDiag::ExpectedType(span.into(), ident, res.kind_name()).into());
        }
        self.push_opt_diag(invisible_segment_diag(self.db, invisible, &path_span));
        let before_args = self.diags.len();
        self.visit_path_args(path, path_span.clone(), scope, false);
        if effect_key
            && self.diags.len() == before_args
            && let PathRes::Ty(ty) | PathRes::TyAlias(_, ty, _) = res
            && ty.has_invalid(self.db)
        {
            self.push_opt_diag(emit_invalid_ty_error(self.db, ty, path_span.into()));
        }
        is_type_res
    }
}

fn family_fault_span<'db>(
    db: &'db dyn HirAnalysisDb,
    path: PathId<'db>,
    ty_span: &LazyTySpan<'db>,
    path_span: LazyPathSpan<'db>,
    site: FaultSite,
) -> DynLazySpan<'db> {
    let seg = path_span.segment(path.segment_index(db));
    let arg_span = |arg: usize| seg.clone().generic_args().arg(arg);
    match site {
        FaultSite::Family => ty_span.clone().into(),
        FaultSite::Trait => seg.ident().into(),
        FaultSite::Arg(arg) => arg_span(arg).into(),
        FaultSite::BindingName(arg) => arg_span(arg).into_assoc_type_arg().name().into(),
        FaultSite::BindingMode(arg) => arg_span(arg).into_assoc_type_arg().generic_args().into(),
        FaultSite::Ty { arg, part } => {
            let base = match path.generic_args(db).data(db).get(arg) {
                Some(GenericArg::AssocType(_)) => arg_span(arg).into_assoc_type_arg().ty(),
                _ => arg_span(arg).into_type_arg().ty(),
            };
            tuple_part_span(base, &part).into()
        }
    }
}

fn tuple_part_span<'db>(mut span: LazyTySpan<'db>, part: &[usize]) -> LazyTySpan<'db> {
    for &idx in part {
        span = span.into_tuple_type().elem_ty(idx);
    }
    span
}

impl<'db> Visitor<'db> for WrittenTyChecker<'_, 'db> {
    fn visit_generic_arg(
        &mut self,
        ctxt: &mut VisitorCtxt<'db, LazyGenericArgSpan<'db>>,
        arg: &GenericArg<'db>,
    ) {
        // A trait checks its own bindings. Anywhere else, lowering rejects a
        // binding whatever it binds.
        if matches!(arg, GenericArg::AssocType(_)) {
            return;
        }

        if matches!(arg, GenericArg::Infer)
            && let Some(span) = ctxt.span()
        {
            self.diags
                .push(TyLowerDiag::InferArgOutsideCall(span.into()).into());
            return;
        }

        // A tuple whose parts carry modes or name a shape is a shape, checked
        // as a product parameter's type is.
        if let GenericArg::Type(type_arg) = arg
            && let Some(ty) = type_arg.ty.to_opt()
            && lower_shape_list(
                self.db,
                ty,
                ctxt.scope(),
                self.assumptions,
                self.lowering_cx,
            )
            .is_some()
            && let Some(span) = ctxt.span()
        {
            let span = span.into_type_arg().ty();
            self.diags
                .extend(maybe_mut_parts(self.db, ty, span.clone()));
            self.diags.extend(check_param_product(
                self.db,
                ty,
                ctxt.scope(),
                span,
                self.assumptions,
                self.lowering_cx,
            ));
            return;
        }

        // Generic args are syntactically ambiguous: `String<N>` may parse `N` as a type
        // even when `String` expects a const generic arg. Avoid emitting spurious
        // type-expected diagnostics for const-like paths in generic-arg position.
        let resolved = if let GenericArg::Type(type_arg) = arg
            && let Some(hir_ty) = type_arg.ty.to_opt()
            && let TypeKind::Path(path_partial) = hir_ty.data(self.db)
            && let Some(path) = path_partial.to_opt()
        {
            Some((
                path,
                resolve_path_with_minter(
                    self.db,
                    path,
                    ctxt.scope(),
                    self.assumptions,
                    true,
                    self.lowering_cx,
                ),
            ))
        } else {
            None
        };

        // A name that can't be told apart isn't missing, as looking it up again
        // as a type would say.
        if let Some((path, Err(err))) = &resolved
            && matches!(
                err.kind,
                PathResErrorKind::Ambiguous(_) | PathResErrorKind::Conflict(_)
            )
            && let Some(span) = ctxt.span()
        {
            let path_span = span.into_type_arg().ty().into_path_type().path();
            self.diags.extend(err.clone().into_diag(
                self.db,
                *path,
                path_span,
                ExpectedPathKind::Value,
            ));
            return;
        }

        if let Some((path, Ok(resolved))) = resolved {
            let is_const_like = match resolved {
                PathRes::Const(..) | PathRes::TraitConst(..) | PathRes::InherentConst(..) => true,
                PathRes::Ty(ty) | PathRes::TyAlias(_, ty, _) => {
                    matches!(ty.data(self.db), TyData::ConstTy(_))
                }
                PathRes::EnumVariant(v) => v.ty.is_unit_variant_only_enum(self.db),
                _ => false,
            };

            if is_const_like {
                if let Some(span) = ctxt.span() {
                    let path_span = span.into_type_arg().ty().into_path_type().path();

                    // Preserve path visibility diagnostics even though we suppress
                    // "expected type" errors for const-like paths in generic-arg
                    // position.
                    let scope = ctxt.scope();
                    let mut invisible = None;
                    let mut check_visibility =
                        |path: PathId<'db>, reso: &mut PathRes<'db>, assoc_trait_nameable| {
                            if invisible.is_some() {
                                return;
                            }
                            invisible = segment_visibility_error(
                                self.db,
                                path,
                                reso,
                                assoc_trait_nameable,
                                scope,
                            );
                        };

                    let resolved = resolve_path_with_observer_and_minter(
                        self.db,
                        path,
                        scope,
                        self.assumptions,
                        true,
                        &mut check_visibility,
                        self.lowering_cx,
                    );
                    match resolved {
                        Ok(_) => {
                            self.push_opt_diag(invisible_segment_diag(
                                self.db, invisible, &path_span,
                            ));
                        }
                        Err(err) => {
                            if matches!(err.kind, PathResErrorKind::PendingDependency(_)) {
                                self.push_opt_diag(invisible_segment_diag(
                                    self.db, invisible, &path_span,
                                ));
                            }
                            if let Some(diag) = err.into_diag(
                                self.db,
                                path,
                                path_span.clone(),
                                ExpectedPathKind::Value,
                            ) {
                                self.diags.push(diag);
                            }
                        }
                    }

                    // Walk the underlying path to validate any nested generic arguments,
                    // but don't validate the path itself as a type.
                    self.visit_path_args(path, path_span, ctxt.scope(), false);
                }
                return;
            }
        }

        walk_generic_arg(self, ctxt, arg);
    }

    fn visit_body(
        &mut self,
        ctxt: &mut VisitorCtxt<'db, crate::core::span::item::LazyBodySpan<'db>>,
        body: crate::core::hir_def::Body<'db>,
    ) {
        // Skip traversing bodies when collecting type-lowering errors from type
        // positions. This avoids emitting name-resolution diagnostics for const
        // expressions that appear inside types (e.g., array lengths or const
        // generic arguments), which are handled by dedicated const-ty lowering.
        if self.walking_untyped_const {
            walk_body(self, ctxt, body);
        }
    }

    fn visit_ty(&mut self, ctxt: &mut VisitorCtxt<'db, LazyTySpan<'db>>, hir_ty: TypeId<'db>) {
        let in_const = std::mem::replace(&mut self.walking_untyped_const, false);
        self.visit_written_type(ctxt, hir_ty);
        self.walking_untyped_const = in_const;
    }

    fn visit_path(&mut self, ctxt: &mut VisitorCtxt<'db, LazyPathSpan<'db>>, path: PathId<'db>) {
        if self.walking_untyped_const {
            walk_path(self, ctxt, path);
        } else {
            self.visit_type_path(path, ctxt.span().unwrap(), ctxt.scope());
        }
    }

    fn visit_trait_ref(
        &mut self,
        ctxt: &mut VisitorCtxt<'db, LazyTraitRefSpan<'db>>,
        trait_ref: crate::core::hir_def::TraitRefId<'db>,
    ) {
        let scope = ctxt.scope();
        let span = ctxt.span().unwrap();
        let Some(path) = trait_ref.path(self.db).to_opt() else {
            return;
        };

        // Visibility check for trait paths mirrors visit_path but expects a Trait.
        let mut invisible = None;
        let mut check_visibility =
            |p: PathId<'db>, reso: &crate::analysis::name_resolution::PathRes<'db>| {
                if invisible.is_some() {
                    return;
                }
                if !reso.is_visible_from(self.db, scope) {
                    invisible = Some((p, reso.name_span(self.db)));
                }
            };

        // TODO(diags): In the future, refine this to walk only generic args
        // under the trait ref and surface kind/arg mismatches with precise
        // spans when available from semantic lowering.
        let resolved = resolve_trait_path_with_observer_and_minter(
            self.db,
            path,
            scope,
            self.assumptions,
            &mut check_visibility,
            self.lowering_cx,
        );
        match resolved {
            Ok(res) => {
                if !matches!(res, crate::analysis::name_resolution::PathRes::Trait(_)) {
                    // Expected a trait in this context
                    self.diags
                        .push(expected_trait_diag(self.db, path, &span, &res));
                }

                self.push_opt_diag(invisible_segment_diag(
                    self.db,
                    invisible,
                    &span.clone().path(),
                ));
            }
            // Written arguments that could be why the trait failed report their
            // own errors, as a bound's do, and what fails through them reports
            // nothing more.
            Err(err) => {
                let before = self.diags.len();
                if !err.is_independent_of_args(self.db) {
                    self.diags.extend(path_arg_diags(
                        self.db,
                        path,
                        span.clone().path(),
                        scope,
                        self.assumptions,
                        self.lowering_cx,
                    ));
                }
                if matches!(err.kind, PathResErrorKind::PendingDependency(_)) {
                    self.push_opt_diag(invisible_segment_diag(
                        self.db,
                        invisible,
                        &span.clone().path(),
                    ));
                    return;
                }
                if self.diags.len() > before {
                    return;
                }
                self.diags.extend(err.into_diag(
                    self.db,
                    path,
                    span.clone().path(),
                    crate::analysis::name_resolution::ExpectedPathKind::Trait,
                ));
            }
        }

        // The trait's generic arguments are types written here too, as in
        // `<S as Tr<Foo<X>>>::Item`. The path itself is not visited as a type
        // path, which would report its segments as expected types.
        for segment in std::iter::successors(Some(path), |path| path.parent(self.db)) {
            let args_span = span
                .clone()
                .path()
                .segment(segment.segment_index(self.db))
                .generic_args();
            let mut args_ctxt = VisitorCtxt::new(self.db, scope, args_span);
            self.visit_generic_arg_list(&mut args_ctxt, segment.generic_args(self.db));
        }
    }
}

pub(crate) fn first_invalid_ty_cause<'db>(
    db: &'db dyn HirAnalysisDb,
    ty: TyId<'db>,
) -> Option<InvalidCause<'db>> {
    struct InvalidCauseVisitor<'db> {
        seen: FxHashSet<TyId<'db>>,
        db: &'db dyn HirAnalysisDb,
        first: Option<InvalidCause<'db>>,
        reportable: Option<InvalidCause<'db>>,
        pending: Option<InvalidCause<'db>>,
    }
    impl<'db> TyVisitor<'db> for InvalidCauseVisitor<'db> {
        fn db(&self) -> &'db dyn HirAnalysisDb {
            self.db
        }
        fn visit_ty(&mut self, ty: TyId<'db>) {
            if self.seen.insert(ty) {
                walk_ty(self, ty);
            }
        }
        fn visit_invalid(&mut self, cause: &InvalidCause<'db>) {
            if matches!(cause, InvalidCause::PendingDependency(..)) {
                self.pending.get_or_insert_with(|| cause.clone());
                return;
            }
            self.first.get_or_insert_with(|| cause.clone());
            if !matches!(
                cause,
                InvalidCause::NotAType(_)
                    | InvalidCause::PathResolutionFailed { .. }
                    | InvalidCause::ParseError
                    | InvalidCause::Other
                    | InvalidCause::CycleRecovery
            ) {
                self.reportable.get_or_insert_with(|| cause.clone());
            }
        }
    }

    if !ty.has_invalid(db) {
        return None;
    }

    let mut visitor = InvalidCauseVisitor {
        seen: FxHashSet::default(),
        db,
        first: None,
        reportable: None,
        pending: None,
    };
    visitor.visit_ty(ty);
    visitor.reportable.or(visitor.first).or(visitor.pending)
}

/// The first failure among deferred const terms whose captures are fully
/// ground. A concrete target demands them so a failing specialization is
/// reported where it is written rather than at a later layout demand.
pub(crate) fn demanded_ground_const_cause<'db>(
    db: &'db dyn HirAnalysisDb,
    ty: TyId<'db>,
) -> Option<InvalidCause<'db>> {
    struct GroundConstDemand<'db> {
        seen: FxHashSet<TyId<'db>>,
        db: &'db dyn HirAnalysisDb,
        definite: Option<InvalidCause<'db>>,
        pending: Option<InvalidCause<'db>>,
    }
    impl<'db> TyVisitor<'db> for GroundConstDemand<'db> {
        fn db(&self) -> &'db dyn HirAnalysisDb {
            self.db
        }
        fn visit_ty(&mut self, ty: TyId<'db>) {
            if self.definite.is_some() || !self.seen.insert(ty) {
                return;
            }
            let (head, args) = ty.decompose_ty_app(self.db);
            if let TyData::TyBase(TyBase::TraitFamily(family)) = head.data(self.db)
                && args.len() == family.subject_slot(self.db) + 1
            {
                // `written_goal_wf` -> `family_goal` owns evaluating top-level
                // const arguments in the written prefix of an applied family;
                // still visit nested constants in non-const arguments, bindings,
                // and the subject.
                let written = usize::from(family.written(self.db));
                for (idx, &arg) in args.iter().enumerate() {
                    if idx < written && matches!(arg.data(self.db), TyData::ConstTy(_)) {
                        continue;
                    }
                    self.visit_ty(arg);
                }
                return;
            }
            if let TyData::ConstTy(const_ty) = ty.data(self.db)
                && matches!(
                    const_ty.data(self.db),
                    ConstTyData::UnEvaluated { .. } | ConstTyData::Computation { .. }
                )
                && ty_is_fully_ground(self.db, ty)
            {
                if let Some(cause) =
                    first_invalid_ty_cause(self.db, const_ty.evaluate(self.db, None).ty(self.db))
                {
                    if matches!(cause, InvalidCause::PendingDependency(..)) {
                        self.pending.get_or_insert(cause);
                    } else {
                        self.definite = Some(cause);
                    }
                }
                return;
            }
            walk_ty(self, ty);
        }
    }

    let mut visitor = GroundConstDemand {
        seen: FxHashSet::default(),
        db,
        definite: None,
        pending: None,
    };
    visitor.visit_ty(ty);
    visitor.definite.or(visitor.pending)
}

/// The diagnostic that `error`, which completing the arguments of `trait_`
/// gave, reports at `span`: the one a bound `subject: Trait<..>` reports for
/// the same trait reference.
pub(crate) fn trait_arg_error_diag<'db>(
    db: &'db dyn HirAnalysisDb,
    trait_: crate::hir_def::Trait<'db>,
    error: &TraitArgError<'db>,
    span: DynLazySpan<'db>,
) -> Option<TyDiagCollection<'db>> {
    let ident = trait_.name(db).to_opt()?;
    Some(match error.clone() {
        TraitArgError::InvalidArg {
            arg,
            applied_default,
        } => {
            let fault = emit_invalid_ty_error(db, arg, span.clone())?;
            if applied_default {
                TyLowerDiag::RevealedConstFault {
                    site: span,
                    revealed_by: RevealedBy::AppliedDefault,
                    fault: Box::new(fault),
                }
                .into()
            } else {
                fault
            }
        }
        TraitArgError::ArgNumMismatch { expected, given } => PathResDiag::ArgNumMismatch {
            span,
            ident,
            expected,
            given,
        }
        .into(),
        TraitArgError::ArgKindMisMatch { expected, given }
        | TraitArgError::AssocArgKindMismatch { expected, given } => PathResDiag::ArgKindMismatch {
            span,
            ident,
            expected,
            given,
        }
        .into(),
        TraitArgError::ArgTypeMismatch { expected, given } => PathResDiag::ArgTypeMismatch {
            span,
            ident,
            expected,
            given,
        }
        .into(),
        TraitArgError::Ignored => return None,
    })
}

pub fn emit_invalid_ty_error<'db>(
    db: &'db dyn HirAnalysisDb,
    ty: TyId<'db>,
    span: DynLazySpan<'db>,
) -> Option<TyDiagCollection<'db>> {
    first_invalid_ty_cause(db, ty).and_then(|cause| diag_from_invalid_cause(span, &cause))
}

pub(crate) fn diag_from_invalid_cause<'db>(
    span: DynLazySpan<'db>,
    cause: &InvalidCause<'db>,
) -> Option<TyDiagCollection<'db>> {
    Some(match cause.clone() {
        InvalidCause::CarryConstruction(ty, adt) => {
            TyLowerDiag::CarryConstruction { span, ty, adt }.into()
        }
        InvalidCause::NotFullyApplied => TyLowerDiag::ExpectedStarKind(span).into(),

        InvalidCause::ModeNotType => TyLowerDiag::ModeNotType(span).into(),

        InvalidCause::ModeArgNotShape => TyLowerDiag::ModeArgNotShape(span).into(),

        InvalidCause::InferArgOutsideCall => TyLowerDiag::InferArgOutsideCall(span).into(),
        InvalidCause::NamedKindInType => TyLowerDiag::NamedKindInType(span).into(),
        InvalidCause::KindArgOutsideType => TyLowerDiag::KindArgOutsideType(span).into(),

        InvalidCause::AssocBindingNotOnTrait => TyLowerDiag::AssocBindingNotOnTrait(span).into(),

        InvalidCause::ViewPart { view } => TyLowerDiag::ViewTypeMode {
            span,
            ty: view,
            mode: "part of another type",
        }
        .into(),

        InvalidCause::KindMismatch { expected, given } => TyLowerDiag::InvalidTypeArgKind {
            span,
            expected,
            given,
        }
        .into(),

        InvalidCause::TooManyGenericArgs { expected, given } => TyLowerDiag::TooManyGenericArgs {
            span,
            expected,
            given,
        }
        .into(),

        InvalidCause::StringTooLarge { max, given } => {
            TyLowerDiag::StringTooLarge { span, max, given }.into()
        }

        InvalidCause::InvalidConstParamTy => TyLowerDiag::InvalidConstParamTy(span).into(),

        InvalidCause::RecursiveConstParamTy => TyLowerDiag::RecursiveConstParamTy(span).into(),

        InvalidCause::ConstTyMismatch { expected, given } => TyLowerDiag::ConstTyMismatch {
            span,
            expected,
            given,
        }
        .into(),

        InvalidCause::ConstTyExpected { expected } => {
            TyLowerDiag::ConstTyExpected { span, expected }.into()
        }

        InvalidCause::NormalTypeExpected { given } => {
            TyLowerDiag::NormalTypeExpected { span, given }.into()
        }

        InvalidCause::UnboundTypeAliasParam {
            alias,
            n_given_args,
        } => TyLowerDiag::UnboundTypeAliasParam {
            span,
            alias,
            n_given_args,
        }
        .into(),

        InvalidCause::AliasCycle(cycle) => TyLowerDiag::TypeAliasCycle {
            cycle: cycle.to_vec(),
        }
        .into(),

        InvalidCause::InvalidConstTyExpr { body } => {
            TyLowerDiag::InvalidConstTyExpr(body.span().into()).into()
        }

        InvalidCause::ConstEvalUnsupported { body, expr } => {
            TyLowerDiag::ConstEvalUnsupported(expr.span(body).into()).into()
        }

        InvalidCause::ConstEvalAssertionFailed {
            body,
            expr,
            message,
        } => TyLowerDiag::ConstEvalAssertionFailed {
            span: expr.span(body).into(),
            message,
        }
        .into(),

        InvalidCause::ConstEvalAborted { body, expr, abort } => TyLowerDiag::ConstEvalAborted {
            span: expr.span(body).into(),
            abort,
        }
        .into(),

        InvalidCause::ConstEvalNonConstCall { body, expr } => {
            TyLowerDiag::ConstEvalNonConstCall(expr.span(body).into()).into()
        }
        InvalidCause::ConstEvalCapabilityDenied {
            body,
            expr,
            required,
        } => TyLowerDiag::ConstEvalCapabilityDenied {
            span: expr.span(body).into(),
            required,
        }
        .into(),

        InvalidCause::ConstEvalDivisionByZero { body, expr } => {
            TyLowerDiag::ConstEvalDivisionByZero(expr.span(body).into()).into()
        }

        InvalidCause::ConstEvalOutOfBounds { body, expr } => {
            TyLowerDiag::ConstEvalOutOfBounds(expr.span(body).into()).into()
        }

        InvalidCause::ConstEvalInvalidOperation {
            body,
            expr,
            message,
        } => TyLowerDiag::ConstEvalInvalidOperation {
            span: expr.span(body).into(),
            message,
        }
        .into(),

        InvalidCause::ConstEvalUserFail { body, expr, report } => TyLowerDiag::ConstEvalUserFail {
            span: expr.span(body).into(),
            report,
        }
        .into(),

        InvalidCause::ConstEvalInvalidBorrow { body, expr } => {
            TyLowerDiag::ConstEvalInvalidBorrow(expr.span(body).into()).into()
        }

        InvalidCause::ConstEvalInvalidProviderUse { body, expr } => {
            TyLowerDiag::ConstEvalInvalidProviderUse(expr.span(body).into()).into()
        }

        InvalidCause::ConstEvalVariantMismatch { body, expr } => {
            TyLowerDiag::ConstEvalVariantMismatch(expr.span(body).into()).into()
        }

        InvalidCause::ConstEvalUninitializedLocal { body, expr } => {
            TyLowerDiag::ConstEvalUninitializedLocal(expr.span(body).into()).into()
        }

        InvalidCause::ConstEvalInvariant {
            body,
            expr,
            message,
        } => TyLowerDiag::ConstEvalInvariant {
            span: expr.span(body).into(),
            message,
        }
        .into(),

        InvalidCause::ConstEvalArithmeticOverflow { body, expr } => {
            TyLowerDiag::ConstEvalArithmeticOverflow(expr.span(body).into()).into()
        }

        InvalidCause::ConstEvalNegativeExponent { body, expr } => {
            TyLowerDiag::ConstEvalNegativeExponent(expr.span(body).into()).into()
        }

        InvalidCause::IntLiteralOutOfRange {
            body,
            expr,
            literal,
            ty,
        } => TyLowerDiag::IntLiteralOutOfRange {
            span: expr.span(body).into(),
            literal,
            ty,
        }
        .into(),

        InvalidCause::ConstEvalStepLimitExceeded { body, expr } => {
            TyLowerDiag::ConstEvalStepLimitExceeded(expr.span(body).into()).into()
        }

        InvalidCause::ConstEvalRecursionLimitExceeded { body, expr } => {
            TyLowerDiag::ConstEvalRecursionLimitExceeded(expr.span(body).into()).into()
        }

        InvalidCause::ConstEvalRecursiveConst { body, expr } => {
            TyLowerDiag::ConstEvalRecursiveConst(expr.span(body).into()).into()
        }

        InvalidCause::ConstEvalBodyCheck { diagnostic, .. } => {
            TyLowerDiag::ConstEvalBodyCheck(diagnostic).into()
        }

        InvalidCause::PendingDependency(..) => return None,
        InvalidCause::TypeLoweringCycle => TyLowerDiag::TypeLoweringCycle(span).into(),

        InvalidCause::TypeNormalizationLimit => TyLowerDiag::TypeNormalizationLimit(span).into(),

        InvalidCause::Family(fault) => {
            // The written family check owns this refusal and checks whether
            // the declaration already reported the parameter.
            if matches!(*fault, FamilyFault::NonPlainConstParam { .. }) {
                return None;
            }
            fault.diag(|_| span.clone())
        }

        InvalidCause::NotAType(_) => return None,

        // Reported where the impl defines it.
        InvalidCause::DivergentAssocTy => return None,

        // These errors should be caught and reported elsewhere
        InvalidCause::PathResolutionFailed { .. }
        | InvalidCause::ParseError
        | InvalidCause::CycleRecovery
        | InvalidCause::Other => return None,
    })
}

#[cfg(test)]
thread_local! {
    static WRITTEN_TY_VISITS: std::cell::Cell<usize> = const { std::cell::Cell::new(0) };
}

#[cfg(test)]
mod tests {
    use super::WRITTEN_TY_VISITS;
    use crate::test_db::HirAnalysisTestDb;

    /// The error codes that `source`'s last type alias reports for its target
    /// type, one for each diagnostic the visitor pushed, and how many written
    /// types were visited to check it.
    fn alias_errors(source: &str) -> (Vec<String>, usize) {
        let mut db = HirAnalysisTestDb::default();
        let file = db.new_stand_alone("written.fe".into(), source);
        let (top_mod, _) = db.top_mod(file);
        let alias = *top_mod
            .all_type_aliases(&db)
            .last()
            .expect("the source has a type alias");
        WRITTEN_TY_VISITS.with(|count| count.set(0));
        let codes = alias
            .ty_errors(&db)
            .iter()
            .map(|diag| diag.to_voucher().to_complete(&db).error_code.to_string())
            .collect();
        (codes, WRITTEN_TY_VISITS.with(|count| count.get()))
    }

    /// The error codes that the type of the first parameter of `source`'s last
    /// function reports, and how many written types were visited to check it.
    fn param_errors(source: &str) -> (Vec<String>, usize) {
        let mut db = HirAnalysisTestDb::default();
        let file = db.new_stand_alone("written.fe".into(), source);
        let (top_mod, _) = db.top_mod(file);
        let func = *top_mod
            .all_funcs(&db)
            .last()
            .expect("the source has a function");
        let param = func
            .params(&db)
            .next()
            .expect("the function has a parameter");
        WRITTEN_TY_VISITS.with(|count| count.set(0));
        let codes = param
            .ty_diags(&db)
            .iter()
            .map(|diag| diag.to_voucher().to_complete(&db).error_code.to_string())
            .collect();
        (codes, WRITTEN_TY_VISITS.with(|count| count.get()))
    }

    /// The check of a family reports each fault once, however many of the
    /// family's arguments are checked for it: a `mut?` in a shape argument is
    /// the fault of the family, and the check of the argument leaves it.
    #[test]
    fn a_mut_part_of_a_family_shape_is_reported_once() {
        let source = "trait TakeShape<shape A> {}\nstruct Fam<P: * -> Constraint> {}\ntype A = Fam<trait TakeShape<(mut? u8, u8)>>\n";
        let (codes, _) = alias_errors(source);
        assert_eq!(codes, ["3-0085"], "{codes:?}");
    }

    /// Checking a family that nests `d` levels deep visits the types written
    /// at each level once, and does not walk into the levels inside it again at
    /// each level: the work grows with `d`, not with `d` squared. The count of
    /// written types visited is what is bounded, so the test does not depend on
    /// how long the check takes.
    #[test]
    fn the_check_of_nested_families_is_linear_in_the_depth() {
        let nested = |depth: usize| {
            format!(
                "trait Rel<T> {{}}\nstruct Fam<P: * -> Constraint> {{}}\nfn f(_ x: {}u8{}) {{}}\n",
                "Fam<trait Rel<".repeat(depth),
                ">>".repeat(depth)
            )
        };
        let (shallow_codes, shallow) = param_errors(&nested(10));
        let (deep_codes, deep) = param_errors(&nested(20));
        assert!(shallow_codes.is_empty() && deep_codes.is_empty());
        assert!(shallow >= 20, "{shallow}");
        // Twice the depth is twice the work, with a little for the ends.
        assert!(
            deep <= 2 * shallow + 2,
            "{shallow} types at 10, {deep} at 20"
        );
    }
}
