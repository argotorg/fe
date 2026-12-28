use common::ingot::IngotKind;
use parser::ast::{self, GenericArgsOwner};

use super::FileLowerCtxt;
use crate::core::hir_def::{
    AssocTypeGenericArg, Body, GenericArg, GenericArgListId, IdentId, Partial, PathId, TraitRefId,
    TupleTypeId, TypeGenericArg, TypeId, TypeKind, TypeMode, TypeSource,
};

impl<'db> TypeId<'db> {
    pub(super) fn lower_ast(ctxt: &mut FileLowerCtxt<'db>, ast: ast::Type) -> Self {
        Self::lower_ast_source(ctxt, ast).ty()
    }

    pub(super) fn lower_ast_source(
        ctxt: &mut FileLowerCtxt<'db>,
        ast: ast::Type,
    ) -> TypeSource<'db> {
        let kind = match ast.kind() {
            ast::TypeKind::Ptr(ty) => {
                let inner = Self::lower_ast_partial(ctxt, ty.inner());
                if ty.star2().is_some() {
                    let inner = Partial::Present(TypeId::new(ctxt.db(), TypeKind::Ptr(inner)));
                    TypeKind::Ptr(inner)
                } else {
                    TypeKind::Ptr(inner)
                }
            }

            ast::TypeKind::Mode(ty) => {
                let mode = match ty.mode() {
                    Some(ast::TypeMode::Mut(_)) => TypeMode::Mut,
                    Some(ast::TypeMode::MaybeMut(_)) => TypeMode::MaybeMut,
                    Some(ast::TypeMode::Ref(_)) => TypeMode::Ref,
                    Some(ast::TypeMode::Own(_)) => TypeMode::Own,
                    None => TypeMode::Ref,
                };
                let inner = Self::lower_ast_partial(ctxt, ty.inner());
                TypeKind::Mode(mode, inner)
            }

            ast::TypeKind::Path(ty) => {
                if let Some(path_ast) = ty.path() {
                    let mut segs = path_ast.clone().into_iter();
                    if let (Some(first), None) = (segs.next(), segs.next())
                        && first.generic_args().is_none()
                        && let Some(ast::PathSegmentKind::Ident(ident)) = first.kind()
                        && let Some(captured_ty) = ctxt.lookup_quote_capture(
                            ident.text(),
                            super::generated::CaptureDomain::Type,
                        )
                    {
                        return TypeSource::Written(ctxt.lower_frozen_ty(&captured_ty));
                    }
                }
                let path = PathId::lower_ast_partial(ctxt, ty.path());
                TypeKind::Path(path)
            }

            ast::TypeKind::Call(call_ty) => {
                let body = Body::lower_call_type(ctxt, &call_ty);
                let generic_args = match call_ty.generic_args() {
                    Some(args) => GenericArgListId::lower_ast(ctxt, args),
                    None => GenericArgListId::none(ctxt.db()),
                };
                TypeKind::Expr(Partial::Present(body), generic_args)
            }

            ast::TypeKind::Expr(expr_ty) => {
                let body = expr_ty
                    .expr()
                    .map(|expr| Body::lower_ast_nameless(ctxt, expr))
                    .into();
                TypeKind::Expr(body, GenericArgListId::none(ctxt.db()))
            }

            ast::TypeKind::Tuple(ty) => TypeKind::Tuple(TupleTypeId::lower_ast(ctxt, ty)),

            ast::TypeKind::Array(ty) => {
                let elem_ty = Self::lower_ast_partial(ctxt, ty.elem_ty());
                let body = ty
                    .len()
                    .map(|ast| Body::lower_ast_nameless(ctxt, ast))
                    .into();
                TypeKind::Array(elem_ty, body)
            }

            ast::TypeKind::Never(_) => TypeKind::Never,
            ast::TypeKind::TraitFamily(family) => {
                TypeKind::TraitFamily(TraitRefId::lower_ast_partial(ctxt, family.trait_ref()))
            }
            ast::TypeKind::QuoteHole(hole) => {
                use common::generation::FrozenHoleValue;
                use parser::ast::prelude::AstNode;
                if let Some(val) = ctxt.lookup_quote_hole(hole.syntax().text_range()) {
                    match val {
                        FrozenHoleValue::Type(frozen_ty) => {
                            return TypeSource::Spliced(ctxt.lower_frozen_ty(&frozen_ty));
                        }
                        FrozenHoleValue::Code(code) => return ctxt.lower_frozen_ty_code(&code),
                        FrozenHoleValue::Ident(ident) => {
                            let path = PathId::from_str(ctxt.db(), &ident.spelling);
                            return TypeSource::Written(TypeId::new(
                                ctxt.db(),
                                TypeKind::Path(Partial::Present(path)),
                            ));
                        }
                        _ => {}
                    }
                }
                TypeKind::Path(Partial::Absent)
            }
        };

        TypeSource::Written(TypeId::new(ctxt.db(), kind))
    }

    pub(super) fn lower_ast_partial(
        ctxt: &mut FileLowerCtxt<'db>,
        ast: Option<ast::Type>,
    ) -> Partial<Self> {
        ast.map(|ast| Self::lower_ast(ctxt, ast)).into()
    }
}

impl<'db> TupleTypeId<'db> {
    pub(super) fn lower_ast(ctxt: &mut FileLowerCtxt<'db>, ast: ast::TupleType) -> Self {
        use common::generation::FrozenHoleValue;
        use parser::ast::prelude::AstNode;

        let mut elem_tys = Vec::new();
        for elem in ast {
            if let ast::TypeKind::QuoteHole(hole) = elem.kind()
                && hole.is_spread()
            {
                if let Some(FrozenHoleValue::Code(code)) =
                    ctxt.lookup_quote_hole(hole.syntax().text_range())
                {
                    ctxt.lower_frozen_ty_list_into(&code, &mut elem_tys);
                }
            } else {
                elem_tys.push(Some(TypeId::lower_ast(ctxt, elem)).into());
            }
        }
        TupleTypeId::new(ctxt.db(), elem_tys)
    }
}

impl<'db> TraitRefId<'db> {
    pub(super) fn lower_ast(ctxt: &mut FileLowerCtxt<'db>, ast: ast::TraitRef) -> Self {
        let path = match ast.fn_shape() {
            // `Fn(own A, B) -> R` is `Fn<(own A, B), Out = R>`: the parameter
            // list is the shape argument, `-> _` leaves `Out` open, and no
            // result is `()`.
            Some(shape) => shape.name().zip(shape.params()).map(|(name, params)| {
                let db = ctxt.db();
                let params = TupleTypeId::lower_ast(ctxt, params).to_ty(db);
                let mut args = vec![GenericArg::Type(TypeGenericArg {
                    ty: Partial::Present(params),
                })];
                if !shape.infers_ret() {
                    let ret = shape.ret_ty().map_or_else(
                        || TupleTypeId::new(db, Vec::new()).to_ty(db),
                        |ty| TypeId::lower_ast(ctxt, ty),
                    );
                    args.push(GenericArg::AssocType(AssocTypeGenericArg {
                        name: Partial::Present(IdentId::new(db, "Out".to_string())),
                        mode: None,
                        ty: Partial::Present(ret),
                    }));
                }
                ctxt.builtin_ingot_path(IngotKind::Core, "core")
                    .push_str(db, "functional")
                    .push_str_args(db, name.text(), GenericArgListId::new(db, args, true))
            }),
            None => ast.path().map(|ast| PathId::lower_ast(ctxt, ast)),
        };
        Self::new(ctxt.db(), Partial::from(path))
    }

    pub(super) fn lower_ast_partial(
        ctxt: &mut FileLowerCtxt<'db>,
        ast: Option<ast::TraitRef>,
    ) -> Partial<Self> {
        ast.map(|ast| Self::lower_ast(ctxt, ast)).into()
    }
}
