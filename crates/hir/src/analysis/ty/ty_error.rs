use crate::{
    hir_def::{
        GenericArg, GenericArgListId, IdentId, ItemKind, PathId, PathKind, Trait, TraitRefId,
        TypeId, TypeKind, TypeMode, scope_graph::ScopeId,
    },
    span::{
        params::{LazyGenericArgListSpan, LazyGenericArgSpan},
        path::LazyPathSpan,
        types::LazyTySpan,
    },
    visitor::{Visitor, VisitorCtxt, prelude::DynLazySpan, walk_generic_arg, walk_path, walk_type},
};

use crate::analysis::{
    HirAnalysisDb,
    name_resolution::{
        ExpectedPathKind, NameResKind, PathRes, PathResErrorKind, Viewer, diagnostics::PathResDiag,
        resolve_path_with_minter, resolve_path_with_observer_and_minter,
        resolve_trait_path_with_observer_and_minter, resolve_type_path_definition,
        trait_arg_path_diag,
    },
    ty::visitor::{TyVisitor, walk_ty},
};

use super::{
    adt_def::AdtDef,
    const_ty::{ConstBodyLowering, ConstTyData, LoweringContext, ty_is_fully_ground},
    diagnostics::{ImplDiag, TraitConstraintDiag, TyDiagCollection, TyLowerDiag},
    normalize::normalize_ty,
    shape::{lower_shape_list, lower_shape_value, param_product_diags, shape_value_diags},
    trait_resolution::{
        PredicateListId, TraitSolveCx, WellFormedness, check_ty_wf, generation::GenerationRequest,
    },
    ty_def::{InvalidCause, Kind, ShapeMode, TyBase, TyData, TyId},
    ty_lower::{lower_hir_ty, lower_hir_ty_in_mode, lower_kind_in_bounds},
};
use crate::core::semantic::mut_grant;
use crate::visitor::prelude::LazyTraitRefSpan;

/// The first record or enum in `ty`, outermost first, that `viewer` cannot see.
fn first_invisible_adt<'db>(
    db: &'db dyn HirAnalysisDb,
    viewer: Viewer<'db>,
    ty: TyId<'db>,
) -> Option<AdtDef<'db>> {
    let (base, args) = ty.decompose_ty_app(db);
    if let TyData::TyBase(TyBase::Adt(adt)) = base.data(db)
        && !viewer.sees(db, adt.scope(db))
    {
        return Some(*adt);
    }
    args.iter()
        .find_map(|arg| first_invisible_adt(db, viewer, *arg))
}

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
            Viewer::written_in(db, scope),
            assumptions,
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
        &mut |p: PathId<'db>, reso: &PathRes<'db>, binding_visibility: Option<bool>| {
            if invisible.is_none()
                && !binding_visibility.unwrap_or_else(|| {
                    reso.is_visible_from(db, p.hygiene_scope(db).unwrap_or(scope))
                })
            {
                invisible = Some((p, reso.name_span(db)));
            }
        },
        &LoweringContext::for_const_bodies(ConstBodyLowering::Eager),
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
/// arguments. An associated-type binding, which lowering never checks,
/// reports any error.
pub(crate) fn path_arg_diags<'db>(
    db: &'db dyn HirAnalysisDb,
    path: PathId<'db>,
    path_span: LazyPathSpan<'db>,
    viewer: Viewer<'db>,
    assumptions: PredicateListId<'db>,
) -> Vec<TyDiagCollection<'db>> {
    let scope = viewer.scope();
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
            if let Some(diag) =
                trait_arg_path_diag(db, path, path_span.clone(), idx, scope, assumptions)
            {
                return vec![diag];
            }
            match arg {
                GenericArg::Type(_) => {
                    let mut vis =
                        HirTyErrVisitor::new(db, assumptions, ConstBodyLowering::Eager, viewer);
                    vis.visit_generic_arg(&mut VisitorCtxt::new(db, scope, span), arg);
                    vis.diags
                }
                GenericArg::AssocType(binding) => {
                    let Some(ty) = binding.ty.to_opt() else {
                        return Vec::new();
                    };
                    let span = span.into_assoc_type_arg();
                    // The trait is named as a trait position names it, which
                    // looks past an associated type of an enclosing trait that
                    // shadows its name.
                    let trait_ = match resolve_trait_path_with_observer_and_minter(
                        db,
                        path,
                        scope,
                        assumptions,
                        &mut |_, _, _| {},
                        &LoweringContext::for_const_bodies(ConstBodyLowering::Eager),
                    ) {
                        Ok(PathRes::Trait(inst)) => Some(inst.def(db)),
                        _ => None,
                    };
                    let decl = binding
                        .name
                        .to_opt()
                        .zip(trait_)
                        .and_then(|(name, trait_)| trait_.assoc_ty(db, name));
                    // A binding names an associated item of the trait itself.
                    if let (Some(name), Some(trait_), None) = (binding.name.to_opt(), trait_, &decl)
                    {
                        return vec![
                            TyLowerDiag::UnknownAssocBinding {
                                span: span.name().into(),
                                name,
                                trait_,
                                declared_by: super_trait_declaring(db, trait_, name),
                            }
                            .into(),
                        ];
                    }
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
                            let diags = shape_value_diags(db, ty, scope, span.clone(), assumptions);
                            if !diags.is_empty() || mode == TypeMode::Mut {
                                return diags;
                            }
                            let value = lower_shape_value(
                                db,
                                ty,
                                scope,
                                assumptions,
                                &LoweringContext::new(),
                            )
                            .at_shape_mode(db, ShapeMode::Ref)
                            .as_shape_part(db);
                            binding
                                .name
                                .to_opt()
                                .zip(mut_grant(db, &value))
                                .map(|(name, param)| {
                                    ImplDiag::ShapeGrantsMut {
                                        primary: span.into(),
                                        name,
                                        param,
                                        bound: true,
                                    }
                                    .into()
                                })
                                .into_iter()
                                .collect()
                        }
                        (true, None) => {
                            vec![TyLowerDiag::ShapeWithoutMode(span.name().into()).into()]
                        }
                        (false, Some(_)) => {
                            vec![TyLowerDiag::ModeArgNotShape(span.generic_args().into()).into()]
                        }
                        (false, None) => {
                            let span = span.ty();
                            let diags =
                                collect_hir_ty_diags(db, scope, ty, span.clone(), assumptions);
                            // A type is of its declaration's kind: `*`, unless
                            // a bound gives another.
                            let expected = decl
                                .and_then(|decl| lower_kind_in_bounds(&decl.bounds))
                                .unwrap_or(Kind::Star);
                            let given = lower_hir_ty(db, ty, scope, assumptions);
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

/// A super trait of `trait_`, directly or through others, that declares the
/// associated type `name`.
fn super_trait_declaring<'db>(
    db: &'db dyn HirAnalysisDb,
    trait_: Trait<'db>,
    name: IdentId<'db>,
) -> Option<Trait<'db>> {
    let mut seen = vec![trait_];
    let mut pending = vec![trait_];
    while let Some(current) = pending.pop() {
        for super_trait in current
            .super_trait_bounds(db)
            .map(|inst| inst.def(db))
            .collect::<Vec<_>>()
        {
            if seen.contains(&super_trait) {
                continue;
            }
            if super_trait.assoc_ty(db, name).is_some() {
                return Some(super_trait);
            }
            seen.push(super_trait);
            pending.push(super_trait);
        }
    }
    None
}

/// Diagnostics for the types written as generic arguments of `path`'s
/// segments, each at its own span, as a written type reports them. `path`
/// itself isn't resolved: its resolution reports its own segments. With
/// `call`, the last segment's arguments are a call's, which infers a `_`.
pub(crate) fn path_generic_arg_diags<'db>(
    db: &'db dyn HirAnalysisDb,
    path: PathId<'db>,
    path_span: LazyPathSpan<'db>,
    viewer: Viewer<'db>,
    assumptions: PredicateListId<'db>,
    call: bool,
) -> Vec<TyDiagCollection<'db>> {
    let mut vis = HirTyErrVisitor::new(db, assumptions, ConstBodyLowering::Eager, viewer);
    vis.visit_path_args(path, path_span, viewer.scope(), call);
    vis.diags
}

/// Diagnostics for the types written in `args`, a method call's generic
/// arguments, each at its own span, as a written type reports them. The
/// call infers a `_`.
pub(crate) fn generic_arg_list_diags<'db>(
    db: &'db dyn HirAnalysisDb,
    args: GenericArgListId<'db>,
    span: LazyGenericArgListSpan<'db>,
    viewer: Viewer<'db>,
    assumptions: PredicateListId<'db>,
) -> Vec<TyDiagCollection<'db>> {
    let mut vis = HirTyErrVisitor::new(db, assumptions, ConstBodyLowering::Eager, viewer);
    for (idx, arg) in args.data(db).iter().enumerate() {
        if !matches!(arg, GenericArg::Infer) {
            vis.visit_generic_arg(
                &mut VisitorCtxt::new(db, viewer.scope(), span.clone().arg(idx)),
                arg,
            );
        }
    }
    vis.diags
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

/// Collect all type-lowering diagnostics for a HIR type.
///
/// This encapsulates the two-phase error collection strategy:
/// 1. First tries to get precise HIR-based errors (path resolution, visibility)
/// 2. Falls back to semantic `InvalidCause` errors if none found
pub fn collect_hir_ty_diags<'db>(
    db: &'db dyn HirAnalysisDb,
    scope: ScopeId<'db>,
    hir_ty: TypeId<'db>,
    span: LazyTySpan<'db>,
    assumptions: PredicateListId<'db>,
) -> Vec<TyDiagCollection<'db>> {
    collect_hir_ty_diags_in_mode(
        db,
        scope,
        hir_ty,
        span,
        assumptions,
        ConstBodyLowering::Eager,
    )
}

/// Collect structural diagnostics for a declaration template. Anonymous const
/// bodies are checked by the declaration's body-validation owner.
pub(crate) fn collect_hir_ty_diags_deferred<'db>(
    db: &'db dyn HirAnalysisDb,
    scope: ScopeId<'db>,
    hir_ty: TypeId<'db>,
    span: LazyTySpan<'db>,
    assumptions: PredicateListId<'db>,
) -> Vec<TyDiagCollection<'db>> {
    collect_hir_ty_diags_in_mode(
        db,
        scope,
        hir_ty,
        span,
        assumptions,
        ConstBodyLowering::Deferred,
    )
}

fn collect_hir_ty_diags_in_mode<'db>(
    db: &'db dyn HirAnalysisDb,
    scope: ScopeId<'db>,
    hir_ty: TypeId<'db>,
    span: LazyTySpan<'db>,
    assumptions: PredicateListId<'db>,
    const_bodies: ConstBodyLowering,
) -> Vec<TyDiagCollection<'db>> {
    // Try precise HIR-based errors first
    let diags = collect_ty_lower_errors_in_mode(
        db,
        Viewer::written_in(db, scope),
        hir_ty,
        span.clone(),
        assumptions,
        const_bodies,
    );
    if !diags.is_empty() {
        return diags;
    }

    // Fall back to semantic errors
    let ty = lower_hir_ty_in_mode(db, hir_ty, scope, assumptions, const_bodies);
    if let Some(diag) = emit_invalid_ty_error(db, ty, span.clone().into()) {
        return vec![diag];
    }

    normalization_limit_diag(db, ty, scope, assumptions, span.into())
        .into_iter()
        .collect()
}

/// Projections in a written type are resolved only when the type is
/// normalized. Report one that cannot be resolved within the normalization
/// limits where it is written: elsewhere it would be an invalid type, which
/// matches any type.
pub(crate) fn normalization_limit_diag<'db>(
    db: &'db dyn HirAnalysisDb,
    ty: TyId<'db>,
    scope: ScopeId<'db>,
    assumptions: PredicateListId<'db>,
    span: DynLazySpan<'db>,
) -> Option<TyDiagCollection<'db>> {
    (ty.has_projection(db)
        && first_invalid_ty_cause(db, normalize_ty(db, ty, scope, assumptions))
            == Some(InvalidCause::TypeNormalizationLimit))
    .then(|| TyLowerDiag::TypeNormalizationLimit(span).into())
}

pub fn collect_ty_lower_errors<'db>(
    db: &'db dyn HirAnalysisDb,
    scope: ScopeId<'db>,
    hir_ty: TypeId<'db>,
    span: LazyTySpan<'db>,
    assumptions: PredicateListId<'db>,
) -> Vec<TyDiagCollection<'db>> {
    collect_ty_lower_errors_in_mode(
        db,
        Viewer::written_in(db, scope),
        hir_ty,
        span,
        assumptions,
        ConstBodyLowering::Eager,
    )
}

/// `collect_ty_lower_errors` for a type written in code that `viewer` looks at:
/// the names of the type are judged by the package that wrote the code.
pub(crate) fn collect_ty_lower_errors_by<'db>(
    db: &'db dyn HirAnalysisDb,
    viewer: Viewer<'db>,
    hir_ty: TypeId<'db>,
    span: LazyTySpan<'db>,
    assumptions: PredicateListId<'db>,
) -> Vec<TyDiagCollection<'db>> {
    collect_ty_lower_errors_in_mode(
        db,
        viewer,
        hir_ty,
        span,
        assumptions,
        ConstBodyLowering::Eager,
    )
}

fn collect_ty_lower_errors_in_mode<'db>(
    db: &'db dyn HirAnalysisDb,
    viewer: Viewer<'db>,
    hir_ty: TypeId<'db>,
    span: LazyTySpan<'db>,
    assumptions: PredicateListId<'db>,
    const_bodies: ConstBodyLowering,
) -> Vec<TyDiagCollection<'db>> {
    let mut vis = HirTyErrVisitor::new(db, assumptions, const_bodies, viewer);
    let mut ctxt = VisitorCtxt::new(db, viewer.scope(), span);
    vis.visit_ty(&mut ctxt, hir_ty);
    vis.diags
}

struct HirTyErrVisitor<'db> {
    db: &'db dyn HirAnalysisDb,
    diags: Vec<TyDiagCollection<'db>>,
    assumptions: PredicateListId<'db>,
    const_bodies: ConstBodyLowering,
    /// Who looks at the names of the type: the package that wrote it, which is
    /// not always the package of its scope.
    viewer: Viewer<'db>,
}

impl<'db> HirTyErrVisitor<'db> {
    fn new(
        db: &'db dyn HirAnalysisDb,
        assumptions: PredicateListId<'db>,
        const_bodies: ConstBodyLowering,
        viewer: Viewer<'db>,
    ) -> Self {
        Self {
            db,
            diags: Vec::new(),
            assumptions,
            const_bodies,
            viewer,
        }
    }

    /// The viewer of a name written at `scope`, a place inside the type.
    fn viewer_at(&self, scope: ScopeId<'db>) -> Viewer<'db> {
        self.viewer.moved_to(scope)
    }

    fn path_context(&self) -> LoweringContext<'db> {
        LoweringContext::for_const_bodies(self.const_bodies)
    }

    fn push_opt_diag(&mut self, diag: Option<TyDiagCollection<'db>>) {
        if let Some(diag) = diag {
            self.diags.push(diag)
        }
    }

    /// Visits what `path`'s segments write. A trait's arguments are checked as
    /// a trait reference's are, since a binding's value depends on what it binds.
    /// With `call`, the last segment's arguments are a call's, which infers a
    /// `_`.
    fn visit_path_args(
        &mut self,
        path: PathId<'db>,
        path_span: LazyPathSpan<'db>,
        scope: ScopeId<'db>,
        call: bool,
    ) {
        let db = self.db;
        if let Some(parent) = path.parent(db) {
            self.visit_path_args(parent, path_span.clone(), scope, false);
        }
        if path.generic_args(db).is_given(db)
            && let Some(NameResKind::Scope(ScopeId::Item(ItemKind::Trait(_)))) =
                resolve_type_path_definition(db, path, scope)
        {
            self.diags.extend(path_arg_diags(
                db,
                path,
                path_span,
                self.viewer_at(scope),
                self.assumptions,
            ));
            return;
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
    }
}

impl<'db> Visitor<'db> for HirTyErrVisitor<'db> {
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
            && lower_shape_list(self.db, ty, ctxt.scope(), self.assumptions).is_some()
            && let Some(span) = ctxt.span()
        {
            let span = span.into_type_arg().ty();
            self.diags
                .extend(maybe_mut_parts(self.db, ty, span.clone()));
            self.diags.extend(param_product_diags(
                self.db,
                ty,
                ctxt.scope(),
                span,
                self.assumptions,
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
                    &self.path_context(),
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
                    let (db, viewer) = (self.db, self.viewer_at(scope));
                    let mut invisible = None;
                    let mut check_visibility =
                        |path: PathId<'db>,
                         reso: &mut PathRes<'db>,
                         quoted_visibility: Option<bool>| {
                            if invisible.is_some() {
                                return;
                            }
                            if !quoted_visibility
                                .unwrap_or_else(|| reso.is_segment_visible_to(db, path, viewer))
                            {
                                invisible = Some((path, reso.name_span(self.db)));
                            }
                        };

                    let resolved = resolve_path_with_observer_and_minter(
                        self.db,
                        path,
                        scope,
                        self.assumptions,
                        true,
                        &mut check_visibility,
                        &self.path_context(),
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
            self.const_bodies,
        );

        // The type of a record's field that generated code splices by name has
        // no path to check. Over the header's parameters it stands for the
        // field's declared type at the header's arguments, and the code that
        // is generated may name only what it can see: a private type of
        // another module is refused, as it is where the header is ground.
        if matches!(hir_ty.data(self.db), TypeKind::AuthoredField(_))
            && ty.has_param(self.db)
            && let Some(adt) = first_invisible_adt(self.db, self.viewer_at(ctxt.scope()), ty)
            && let Some(ident) = adt.adt_ref(self.db).name(self.db)
            && let Some(span) = ctxt.span()
        {
            let definition = adt.adt_ref(self.db).name_span(self.db);
            self.diags
                .push(PathResDiag::Invisible(span.into(), ident, Some(definition)).into());
            return;
        }

        // This will report errors with nested types that are fundamental to the nested type,
        // but will not catch cases where the nested type is fine on its own, but incompatible
        // with the current type we're visiting. An invalid nested type makes the current type
        // invalid too, so it's only reported here if no nested type reported an error; the
        // downside of this is that the diag's span will be too wide (it'll be the span of the
        // current type, not the nested type).
        let before = self.diags.len();
        // If the semantic type is a const type, don't traverse the underlying HIR type
        // structure as a normal type. Const expressions inside types are validated via
        // const-ty lowering/evaluation, and walking their HIR representation as a type
        // produces spurious "expected type" diagnostics for paths like `SALT`.
        if !ty.is_const_ty(self.db) {
            walk_type(self, ctxt, hir_ty);
        }
        if self.diags.len() > before {
            return;
        }

        let span = ctxt.span().unwrap().into();
        match ty.data(self.db) {
            TyData::TyApp(base, _) if matches!(base.data(self.db), TyData::Invalid(..)) => {
                let TyData::Invalid(cause) = base.data(self.db) else {
                    unreachable!()
                };
                self.push_opt_diag(diag_from_invalid_cause(span, cause));
            }
            TyData::Invalid(cause) => self.push_opt_diag(diag_from_invalid_cause(span, cause)),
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
                    self.push_opt_diag(emit_invalid_ty_error(self.db, ty, span))
                }
            }
        }
    }

    fn visit_path(&mut self, ctxt: &mut VisitorCtxt<'db, LazyPathSpan<'db>>, path: PathId<'db>) {
        let scope = ctxt.scope();
        let path_span = ctxt.span().unwrap();
        let (db, viewer) = (self.db, self.viewer_at(scope));

        let mut invisible = None;
        let mut check_visibility =
            |path: PathId<'db>, reso: &mut PathRes<'db>, quoted_visibility: Option<bool>| {
                if invisible.is_some() {
                    return;
                }
                if !quoted_visibility
                    .unwrap_or_else(|| reso.is_segment_visible_to(db, path, viewer))
                {
                    invisible = Some((path, reso.name_span(self.db)));
                }
            };

        let resolved = resolve_path_with_observer_and_minter(
            self.db,
            path,
            scope,
            self.assumptions,
            false,
            &mut check_visibility,
            &self.path_context(),
        );
        let res = match resolved {
            Ok(res) => res,

            // Written arguments that could be why the path failed report their
            // own errors, and what fails through them reports nothing more.
            Err(err) => {
                let before = self.diags.len();
                if !err.is_independent_of_args(self.db) {
                    self.visit_path_args(path, path_span.clone(), scope, false);
                }
                if self.diags.len() == before
                    && let Some(diag) =
                        err.into_diag(self.db, path, path_span.clone(), ExpectedPathKind::Type)
                {
                    self.diags.push(diag);
                }
                return;
            }
        };

        if !matches!(res, PathRes::Ty(_) | PathRes::TyAlias(..)) {
            let ident = path.ident(self.db).unwrap();
            let span = path_span.clone().segment(path.segment_index(self.db));
            self.diags
                .push(PathResDiag::ExpectedType(span.into(), ident, res.kind_name()).into());
        }
        if let Some((path, deriv_span)) = invisible {
            let span = path_span
                .clone()
                .segment(path.segment_index(self.db))
                .ident();
            let ident = path.ident(self.db);
            let diag = PathResDiag::Invisible(span.into(), ident.unwrap(), deriv_span);
            self.diags.push(diag.into());
        }

        self.visit_path_args(path, path_span, scope, false);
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
            |p: PathId<'db>, reso: &PathRes<'db>, quoted_visibility: Option<bool>| {
                if invisible.is_some() {
                    return;
                }
                if !quoted_visibility.unwrap_or_else(|| {
                    reso.is_visible_from(self.db, p.hygiene_scope(self.db).unwrap_or(scope))
                }) {
                    invisible = Some((p, reso.name_span(self.db)));
                }
            };

        let resolved = resolve_trait_path_with_observer_and_minter(
            self.db,
            path,
            scope,
            self.assumptions,
            &mut check_visibility,
            &self.path_context(),
        );
        match resolved {
            Ok(res) => {
                if matches!(res, PathRes::Trait(_)) {
                    self.diags.extend(path_arg_diags(
                        self.db,
                        path,
                        span.clone().path(),
                        self.viewer_at(scope),
                        self.assumptions,
                    ));
                } else {
                    // Expected a trait in this context
                    let ident = path.ident(self.db).unwrap();
                    let seg_span = span.clone().name();
                    self.diags.push(
                        crate::analysis::name_resolution::diagnostics::PathResDiag::ExpectedTrait(
                            seg_span.into(),
                            ident,
                            res.kind_name(),
                        )
                        .into(),
                    );
                }

                // The segment that is not visible is the one named, as for a
                // bound: `hidden` in `outer::hidden::T`, not `T`.
                if let Some((p, deriv_span)) = invisible
                    && let Some(ident) = p.ident(self.db).to_opt()
                {
                    let seg_span = span.path().segment(p.segment_index(self.db)).ident();
                    let diag =
                        crate::analysis::name_resolution::diagnostics::PathResDiag::Invisible(
                            seg_span.into(),
                            ident,
                            deriv_span,
                        );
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
                        self.viewer_at(scope),
                        self.assumptions,
                    ));
                }
                if self.diags.len() == before
                    && let Some(diag) = err.into_diag(
                        self.db,
                        path,
                        span.clone().path(),
                        crate::analysis::name_resolution::ExpectedPathKind::Trait,
                    )
                {
                    self.diags.push(diag);
                }
            }
        }

        // Do not recurse into the trait path via visit_path to avoid emitting
        // type-expected diagnostics for trait-qualified segments.
    }
}

/// Well-formedness of the types written inside qualified paths in `hir_ty`:
/// the self type and the trait's generic arguments of `<T as Trait<..>>::Assoc`.
///
/// Resolving the projection replaces the qualified path with the associated
/// type's definition, so a later check of the resolved type never sees these
/// types. Each ill-formed one is reported at its own span.
///
/// `solve_cx` carries no lexical choices here, so no check can wait for a
/// generated implementation.
pub(crate) fn qualified_path_wf_diags<'db>(
    db: &'db dyn HirAnalysisDb,
    scope: ScopeId<'db>,
    hir_ty: TypeId<'db>,
    span: LazyTySpan<'db>,
    assumptions: PredicateListId<'db>,
    solve_cx: TraitSolveCx<'db>,
) -> Vec<TyDiagCollection<'db>> {
    debug_assert!(solve_cx.choices().is_none());
    let mut pending = Vec::new();
    let diags = qualified_path_wf_diags_under_choices(
        db,
        scope,
        hir_ty,
        span,
        assumptions,
        solve_cx,
        &mut pending,
    );
    debug_assert!(pending.is_empty());
    diags
}

/// [`qualified_path_wf_diags`] under the lexical choices of a body. A check
/// that stops on a generation request reports no diagnostic and leaves the
/// request in `pending`: the type is judged once preparation has served it.
pub(crate) fn qualified_path_wf_diags_under_choices<'db>(
    db: &'db dyn HirAnalysisDb,
    scope: ScopeId<'db>,
    hir_ty: TypeId<'db>,
    span: LazyTySpan<'db>,
    assumptions: PredicateListId<'db>,
    solve_cx: TraitSolveCx<'db>,
    pending: &mut Vec<GenerationRequest<'db>>,
) -> Vec<TyDiagCollection<'db>> {
    struct QualifiedPathWf<'db, 'a> {
        db: &'db dyn HirAnalysisDb,
        /// Assumptions for lowering the written types.
        assumptions: PredicateListId<'db>,
        solve_cx: TraitSolveCx<'db>,
        /// How many qualified paths enclose the current type.
        qualified_depth: usize,
        diags: Vec<TyDiagCollection<'db>>,
        pending: &'a mut Vec<GenerationRequest<'db>>,
    }

    impl<'db> Visitor<'db> for QualifiedPathWf<'db, '_> {
        fn visit_ty(&mut self, ctxt: &mut VisitorCtxt<'db, LazyTySpan<'db>>, hir_ty: TypeId<'db>) {
            if self.qualified_depth > 0
                && let Some(span) = ctxt.span()
            {
                let ty = lower_hir_ty(self.db, hir_ty, ctxt.scope(), self.assumptions);
                if !ty.has_invalid(self.db) {
                    match check_ty_wf(self.db, self.solve_cx, ty) {
                        WellFormedness::IllFormed { goal, subgoal } => {
                            self.diags.push(
                                TraitConstraintDiag::TraitBoundNotSat {
                                    span: span.into(),
                                    primary_goal: goal,
                                    unsat_subgoal: subgoal,
                                    required_by: None,
                                }
                                .into(),
                            );
                            return;
                        }
                        WellFormedness::Pending(request) => self.pending.push(request),
                        WellFormedness::WellFormed => {}
                    }
                }
            }
            walk_type(self, ctxt, hir_ty);
        }

        fn visit_path(
            &mut self,
            ctxt: &mut VisitorCtxt<'db, LazyPathSpan<'db>>,
            path: PathId<'db>,
        ) {
            let qualified = std::iter::successors(Some(path), |path| path.parent(self.db))
                .any(|segment| matches!(segment.kind(self.db), PathKind::QualifiedType { .. }));
            if qualified {
                self.qualified_depth += 1;
            }
            walk_path(self, ctxt, path);
            if qualified {
                self.qualified_depth -= 1;
            }
        }
    }

    let mut visitor = QualifiedPathWf {
        db,
        assumptions,
        solve_cx,
        qualified_depth: 0,
        diags: Vec::new(),
        pending,
    };
    let mut ctxt = VisitorCtxt::new(db, scope, span);
    visitor.visit_ty(&mut ctxt, hir_ty);
    visitor.diags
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

        InvalidCause::TypeLoweringCycle => TyLowerDiag::TypeLoweringCycle(span).into(),

        InvalidCause::TypeNormalizationLimit => TyLowerDiag::TypeNormalizationLimit(span).into(),

        InvalidCause::FieldSpliceOutsideHeader => {
            TyLowerDiag::FieldSpliceOutsideHeader(span).into()
        }

        InvalidCause::NotAType(_) => return None,

        // These errors should be caught and reported elsewhere
        InvalidCause::PathResolutionFailed { .. }
        | InvalidCause::ParseError
        | InvalidCause::Other => return None,
    })
}
