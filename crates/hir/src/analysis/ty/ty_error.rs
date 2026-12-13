use crate::{
    hir_def::{
        GenericArg, GenericArgListId, IdentId, ItemKind, PathId, PathKind, TraitRefId, TypeId,
        TypeKind, TypeMode, scope_graph::ScopeId,
    },
    span::{
        params::{LazyGenericArgListSpan, LazyGenericArgSpan},
        path::LazyPathSpan,
        types::LazyTySpan,
    },
    visitor::{Visitor, VisitorCtxt, prelude::DynLazySpan, walk_generic_arg, walk_type},
};

use crate::analysis::{
    HirAnalysisDb,
    name_resolution::{
        ExpectedPathKind, NameResKind, PathRes, PathResErrorKind, diagnostics::PathResDiag,
        resolve_path_with_minter, resolve_path_with_observer_and_minter,
        resolve_trait_path_definition, resolve_trait_path_with_observer_and_minter,
        resolve_type_path_definition, segment_visibility_error, trait_arg_path_diag,
    },
    ty::visitor::{TyVisitor, walk_ty},
};

use super::{
    const_ty::{ConstBodyLowering, ConstTyData, LoweringContext, ty_is_fully_ground},
    diagnostics::{ImplDiag, RevealedBy, TyDiagCollection, TyLowerDiag},
    normalize::normalize_ty,
    shape::{check_param_product, check_shape_value, lower_shape_list, lower_shape_value},
    trait_lower::TraitArgError,
    trait_resolution::PredicateListId,
    ty_def::{InvalidCause, Kind, ShapeMode, TyData, TyId},
    ty_lower::{lower_hir_ty_in_mode, lower_kind_in_bounds},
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
            span.path(),
            scope,
            assumptions,
            &LoweringContext::new(),
        ));
        diags
    })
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
    let (p, deriv_span) = invisible.filter(|_| resolved.is_ok())?;
    let ident = p.ident(db).to_opt()?;
    let span = path_span.segment(p.segment_index(db)).ident();
    Some(PathResDiag::Invisible(span.into(), ident, deriv_span).into())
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
    let mut bound: Vec<(_, LazyGenericArgSpan<'db>)> = Vec::new();
    let mut duplicates = Vec::new();
    for (arg, span) in path_generic_args(db, path, path_span.clone()) {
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
}

impl<'db> WrittenTyChecker<'_, 'db> {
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
        let db = self.db;
        if let Some(parent) = path.parent(db) {
            self.visit_path_args(parent, path_span.clone(), scope, false);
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
        for (arg, span) in path_generic_args(db, path, path_span) {
            if !(call && matches!(arg, GenericArg::Infer)) {
                self.visit_generic_arg(&mut VisitorCtxt::new(db, scope, span), arg);
            }
        }
        self.diags.len() != before
    }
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
                            if let Some((path, deriv_span)) = invisible
                                && let Some(ident) = path.ident(self.db).to_opt()
                            {
                                let span = path_span
                                    .clone()
                                    .segment(path.segment_index(self.db))
                                    .ident();
                                let diag = PathResDiag::Invisible(span.into(), ident, deriv_span);
                                self.diags.push(diag.into());
                            }
                        }
                        Err(err) => {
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
        _ctxt: &mut VisitorCtxt<'db, crate::core::span::item::LazyBodySpan<'db>>,
        _body: crate::core::hir_def::Body<'db>,
    ) {
        // Skip traversing bodies when collecting type-lowering errors from type
        // positions. This avoids emitting name-resolution diagnostics for const
        // expressions that appear inside types (e.g., array lengths or const
        // generic arguments), which are handled by dedicated const-ty lowering.
    }

    fn visit_ty(&mut self, ctxt: &mut VisitorCtxt<'db, LazyTySpan<'db>>, hir_ty: TypeId<'db>) {
        let ty = lower_hir_ty_in_mode(
            self.db,
            hir_ty,
            ctxt.scope(),
            self.assumptions,
            self.lowering_cx.const_bodies(),
        );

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
        if self.diags.len() > errors_before {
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

        // A type is checked further only when nothing inside it was reported.
        if ty.has_invalid(self.db) || self.diags.len() > errors_before {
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

    fn visit_path(&mut self, ctxt: &mut VisitorCtxt<'db, LazyPathSpan<'db>>, path: PathId<'db>) {
        // Only the key's root can name a trait. Its arguments are ordinary
        // written types.
        let key_mode = self.effect_key.take();
        let effect_key = key_mode.is_some();
        let unresolved_key = matches!(key_mode, Some(WrittenPath::UnresolvedEffectKey));
        let scope = ctxt.scope();
        let path_span = ctxt.span().unwrap();
        let mut invisible = None;
        let mut check_visibility = |path: PathId<'db>,
                                    reso: &mut PathRes<'db>,
                                    assoc_trait_nameable| {
            if invisible.is_some() {
                return;
            }
            invisible = segment_visibility_error(self.db, path, reso, assoc_trait_nameable, scope);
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
                    return;
                }
                if !effect_key
                    && self.diags.len() == before
                    && let Some(diag) =
                        err.into_diag(self.db, path, path_span.clone(), ExpectedPathKind::Type)
                {
                    self.diags.push(diag);
                }
                return;
            }
        };

        if !effect_key
            && !matches!(res, PathRes::Ty(_) | PathRes::TyAlias(..))
            && let Some(ident) = path.ident(self.db).to_opt()
        {
            let span = path_span.clone().segment(path.segment_index(self.db));
            self.diags
                .push(PathResDiag::ExpectedType(span.into(), ident, res.kind_name()).into());
        }
        if let Some((path, deriv_span)) = invisible
            && let Some(ident) = path.ident(self.db).to_opt()
        {
            let span = path_span
                .clone()
                .segment(path.segment_index(self.db))
                .ident();
            let diag = PathResDiag::Invisible(span.into(), ident, deriv_span);
            self.diags.push(diag.into());
        }

        let before_args = self.diags.len();
        self.visit_path_args(path, path_span.clone(), scope, false);
        if effect_key
            && self.diags.len() == before_args
            && let PathRes::Ty(ty) | PathRes::TyAlias(_, ty, _) = res
            && ty.has_invalid(self.db)
        {
            self.push_opt_diag(emit_invalid_ty_error(self.db, ty, path_span.into()));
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
                    if let Some(ident) = path.ident(self.db).to_opt() {
                        let seg_span = span.clone().name();
                        self.diags.push(
                            PathResDiag::ExpectedTrait(seg_span.into(), ident, res.kind_name())
                                .into(),
                        );
                    } else {
                        let ident = IdentId::new(self.db, path.pretty_print(self.db));
                        self.diags.push(
                            PathResDiag::ExpectedTrait(
                                span.clone().path().into(),
                                ident,
                                res.kind_name(),
                            )
                            .into(),
                        );
                    }
                }

                if let Some((p, deriv_span)) = invisible
                    && let Some(ident) = p.ident(self.db).to_opt()
                {
                    let seg_span = span
                        .clone()
                        .path()
                        .segment(p.segment_index(self.db))
                        .ident();
                    let diag = PathResDiag::Invisible(seg_span.into(), ident, deriv_span);
                    self.diags.push(diag.into());
                }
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
        db: &'db dyn HirAnalysisDb,
        first: Option<InvalidCause<'db>>,
        reportable: Option<InvalidCause<'db>>,
    }
    impl<'db> TyVisitor<'db> for InvalidCauseVisitor<'db> {
        fn db(&self) -> &'db dyn HirAnalysisDb {
            self.db
        }
        fn visit_invalid(&mut self, cause: &InvalidCause<'db>) {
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
        db,
        first: None,
        reportable: None,
    };
    visitor.visit_ty(ty);
    visitor.reportable.or(visitor.first)
}

/// The first failure among deferred const terms whose captures are fully
/// ground. A concrete target demands them so a failing specialization is
/// reported where it is written rather than at a later layout demand.
pub(crate) fn demanded_ground_const_cause<'db>(
    db: &'db dyn HirAnalysisDb,
    ty: TyId<'db>,
) -> Option<InvalidCause<'db>> {
    struct GroundConstDemand<'db> {
        db: &'db dyn HirAnalysisDb,
        cause: Option<InvalidCause<'db>>,
    }
    impl<'db> TyVisitor<'db> for GroundConstDemand<'db> {
        fn db(&self) -> &'db dyn HirAnalysisDb {
            self.db
        }
        fn visit_ty(&mut self, ty: TyId<'db>) {
            if self.cause.is_some() {
                return;
            }
            if let TyData::ConstTy(const_ty) = ty.data(self.db)
                && matches!(
                    const_ty.data(self.db),
                    ConstTyData::UnEvaluated { .. } | ConstTyData::Computation { .. }
                )
                && ty_is_fully_ground(self.db, ty)
            {
                self.cause =
                    first_invalid_ty_cause(self.db, const_ty.evaluate(self.db, None).ty(self.db));
                return;
            }
            walk_ty(self, ty);
        }
    }

    let mut visitor = GroundConstDemand { db, cause: None };
    visitor.visit_ty(ty);
    visitor.cause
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
        InvalidCause::NotFullyApplied => TyLowerDiag::ExpectedStarKind(span).into(),

        InvalidCause::ModeNotType => TyLowerDiag::ModeNotType(span).into(),

        InvalidCause::ModeArgNotShape => TyLowerDiag::ModeArgNotShape(span).into(),

        InvalidCause::InferArgOutsideCall => TyLowerDiag::InferArgOutsideCall(span).into(),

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

        InvalidCause::TypeLoweringCycle => TyLowerDiag::TypeLoweringCycle(span).into(),

        InvalidCause::TypeNormalizationLimit => TyLowerDiag::TypeNormalizationLimit(span).into(),

        InvalidCause::Family(fault) => fault.diag(|_| span.clone()),

        InvalidCause::NotAType(_) => return None,

        // These errors should be caught and reported elsewhere
        InvalidCause::PathResolutionFailed { .. }
        | InvalidCause::ParseError
        | InvalidCause::CycleRecovery
        | InvalidCause::Other => return None,
    })
}
