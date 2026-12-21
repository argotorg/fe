use parser::{SyntaxKind, ast};

use super::FileLowerCtxt;
use crate::core::hir_def::{
    Body, BodyKind, IdentId, Partial, TrackedItemVariant, TypeId, TypeKind, TypeMode, params::*,
};

impl<'db> GenericArgListId<'db> {
    pub(super) fn lower_ast(ctxt: &mut FileLowerCtxt<'db>, ast: ast::GenericArgList) -> Self {
        use parser::ast::prelude::AstNode;
        let mut args = Vec::new();
        for arg in ast {
            if let ast::GenericArgKind::Type(ref type_arg) = arg.kind()
                && let Some(ty) = type_arg.ty()
                && let ast::TypeKind::QuoteHole(hole) = ty.kind()
                && hole.is_spread()
                && let Some(common::generation::FrozenHoleValue::Code(code)) =
                    ctxt.lookup_quote_hole(hole.syntax().text_range())
            {
                let mut expanded = Vec::new();
                ctxt.lower_frozen_ty_list(&code, &mut expanded);
                for t in expanded {
                    args.push(GenericArg::Type(TypeGenericArg {
                        ty: Partial::Present(t),
                    }));
                }
                continue;
            }
            args.push(GenericArg::lower_ast(ctxt, arg));
        }
        Self::new(ctxt.db(), args, true)
    }

    pub(super) fn lower_ast_opt(
        ctxt: &mut FileLowerCtxt<'db>,
        ast: Option<ast::GenericArgList>,
    ) -> Self {
        ast.map(|ast| Self::lower_ast(ctxt, ast))
            .unwrap_or_else(|| Self::none(ctxt.db()))
    }
}

impl<'db> GenericParamListId<'db> {
    pub(super) fn lower_ast(ctxt: &mut FileLowerCtxt<'db>, ast: ast::GenericParamList) -> Self {
        let mut params = Vec::new();
        let mut kind_params = Vec::new();
        for (ast_idx, param) in ast.into_iter().enumerate() {
            match param.kind() {
                ast::GenericParamKind::Kind(kind_param) => {
                    kind_params.push(KindGenericParam {
                        name: IdentId::lower_token_partial(ctxt, kind_param.name()),
                        ast_idx,
                    });
                }
                _ => {
                    params.push(GenericParam::lower_ast(ctxt, param));
                }
            }
        }
        Self::new(ctxt.db(), params, kind_params)
    }

    pub(super) fn lower_ast_opt(
        ctxt: &mut FileLowerCtxt<'db>,
        ast: Option<ast::GenericParamList>,
    ) -> Self {
        ast.map(|ast| Self::lower_ast(ctxt, ast))
            .unwrap_or_else(|| Self::new(ctxt.db(), Vec::new(), Vec::new()))
    }
}

/// A `...` where a function takes no variadic arguments, reported while
/// lowering its parameters.
#[derive(Debug, Clone, PartialEq, Eq, Hash)]
pub struct VariadicParamError {
    pub kind: VariadicParamErrorKind,
    pub file: common::file::File,
    pub primary_range: parser::TextRange,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub enum VariadicParamErrorKind {
    /// In a function that is not `extern`, a closure or a contract's `init`.
    OutsideExtern,
    /// In an `extern` function, before another parameter.
    NotLast,
}

impl<'db> FuncParamListId<'db> {
    /// Lowers the parameters of `ast`, of an `extern` function with
    /// `is_extern`. A `...` stands for no parameter, so the others keep
    /// their positions in `ast`, which name destructured parameters, and a
    /// `...` anywhere but at the end of an `extern` function's is reported.
    pub(super) fn lower_ast(
        ctxt: &mut FileLowerCtxt<'db>,
        ast: ast::FuncParamList,
        is_extern: bool,
    ) -> Self {
        let params: Vec<_> = ast.clone().into_iter().collect();
        let file = ctxt.top_mod().file(ctxt.db());
        for (idx, param) in params.iter().enumerate() {
            let Some(token) = param.variadic_token() else {
                continue;
            };
            let kind = if !is_extern {
                VariadicParamErrorKind::OutsideExtern
            } else if idx + 1 < params.len() {
                VariadicParamErrorKind::NotLast
            } else {
                continue;
            };
            ctxt.report(VariadicParamError {
                kind,
                file,
                primary_range: token.text_range(),
            });
        }
        use parser::ast::prelude::AstNode;

        let mut lowered = Vec::new();
        for child in ast.syntax().children() {
            if let Some(hole) = ast::QuoteHole::cast(child.clone()) {
                if let Some(common::generation::FrozenHoleValue::Code(code)) =
                    ctxt.lookup_quote_hole(hole.syntax().text_range())
                {
                    ctxt.lower_frozen_params_into(&code, &mut lowered);
                }
            } else if let Some(param) = ast::FuncParam::cast(child)
                && param.variadic_token().is_none()
            {
                let idx = lowered.len();
                lowered.push(FuncParam::lower_ast(ctxt, param, idx));
            }
        }
        Self::new(ctxt.db(), lowered)
    }
}

impl<'db> WhereClauseId<'db> {
    pub(super) fn lower_ast(ctxt: &mut FileLowerCtxt<'db>, ast: ast::WhereClause) -> Self {
        use parser::ast::prelude::AstNode;
        let mut const_idx = 0;
        let mut predicates = Vec::new();
        for pred in ast {
            match pred.kind() {
                ast::WherePredicateKind::Type(pred) => {
                    predicates.push(WhereClausePredicate::Type(WherePredicate::lower_ast(
                        ctxt, pred,
                    )));
                }
                ast::WherePredicateKind::Const(pred) => {
                    let body = Body::lower_ast_with_variant(
                        ctxt,
                        pred.expr(),
                        None,
                        TrackedItemVariant::WhereConstPredicate(const_idx),
                        BodyKind::Anonymous,
                    );
                    const_idx += 1;
                    predicates.push(WhereClausePredicate::Const(body));
                }
                ast::WherePredicateKind::Hole(hole) => {
                    if let Some(common::generation::FrozenHoleValue::Code(nested)) =
                        ctxt.lookup_quote_hole(hole.syntax().text_range())
                    {
                        ctxt.lower_frozen_where_code(&nested, &mut predicates);
                        const_idx = predicates
                            .iter()
                            .filter(|p| matches!(p, WhereClausePredicate::Const(_)))
                            .count() as u32;
                    }
                }
            }
        }
        Self::new(ctxt.db(), predicates)
    }

    pub(super) fn lower_ast_opt(
        ctxt: &mut FileLowerCtxt<'db>,
        ast: Option<ast::WhereClause>,
    ) -> Self {
        ast.map(|ast| Self::lower_ast(ctxt, ast))
            .unwrap_or_else(|| Self::new(ctxt.db(), Vec::new()))
    }
}

impl<'db> TypeGenericParam<'db> {
    fn lower_ast(ctxt: &mut FileLowerCtxt<'db>, ast: ast::TypeGenericParam) -> Self {
        let name = IdentId::lower_token_partial(ctxt, ast.name());
        let bounds = ast
            .bounds()
            .map(|bounds| {
                bounds
                    .into_iter()
                    .map(|bound| TypeBound::lower_ast(ctxt, bound))
                    .collect()
            })
            .unwrap_or_default();
        let default_ty = ast.default_ty().map(|ty| TypeId::lower_ast(ctxt, ty));

        Self {
            name,
            bounds,
            default_ty,
        }
    }
}

impl<'db> ConstGenericParam<'db> {
    fn lower_ast(ctxt: &mut FileLowerCtxt<'db>, ast: ast::ConstGenericParam) -> Self {
        let name = IdentId::lower_token_partial(ctxt, ast.name());
        let ty = TypeId::lower_ast_partial(ctxt, ast.ty());
        let default = ast
            .default_expr()
            .map(|expr| Body::lower_ast_nameless(ctxt, expr));
        Self { name, ty, default }
    }
}

impl<'db> GenericArg<'db> {
    fn lower_ast(ctxt: &mut FileLowerCtxt<'db>, ast: ast::GenericArg) -> Self {
        match ast.kind() {
            ast::GenericArgKind::Type(type_param) => {
                use parser::ast::GenericArgsOwner;
                if let Some(ty_ast) = type_param.ty()
                    && let ast::TypeKind::Path(path_ty) = ty_ast.kind()
                    && let Some(path_ast) = path_ty.path()
                {
                    let mut segs = path_ast.into_iter();
                    if let (Some(first), None) = (segs.next(), segs.next())
                        && first.generic_args().is_none()
                        && let Some(ast::PathSegmentKind::Ident(ident)) = first.kind()
                        && !ctxt.is_quote_capture_shadowed(
                            ident.text(),
                            super::generated::CaptureDomain::Type,
                        )
                        && ctxt
                            .lookup_quote_capture(
                                ident.text(),
                                super::generated::CaptureDomain::Type,
                            )
                            .is_none()
                        && let Some(common::generation::FrozenTy::Const(fc)) = ctxt
                            .lookup_quote_capture(
                                ident.text(),
                                super::generated::CaptureDomain::Value,
                            )
                    {
                        let body = ctxt.lower_frozen_const_body(&fc);
                        return ConstGenericArg {
                            value: Partial::Present(body),
                        }
                        .into();
                    }
                }
                TypeGenericArg::lower_ast(ctxt, type_param).into()
            }
            ast::GenericArgKind::Const(const_param) => {
                ConstGenericArg::lower_ast(ctxt, const_param).into()
            }
            ast::GenericArgKind::AssocType(assoc_type_param) => {
                AssocTypeGenericArg::lower_ast(ctxt, assoc_type_param).into()
            }
            ast::GenericArgKind::Mode(mode) => Self::Mode(if mode.is_mut() {
                TypeMode::Mut
            } else {
                TypeMode::Ref
            }),
            ast::GenericArgKind::Infer(_) => Self::Infer,
            ast::GenericArgKind::Kind(kind_arg) => {
                Self::Kind(KindBound::lower_ast_opt(ctxt, kind_arg.kind_bound()))
            }
        }
    }
}

impl<'db> TypeGenericArg<'db> {
    fn lower_ast(ctxt: &mut FileLowerCtxt<'db>, ast: ast::TypeGenericArg) -> Self {
        let ty = TypeId::lower_ast_partial(ctxt, ast.ty());
        Self { ty }
    }
}

impl<'db> ConstGenericArg<'db> {
    fn lower_ast(ctxt: &mut FileLowerCtxt<'db>, ast: ast::ConstGenericArg) -> Self {
        let value = ast
            .expr()
            .map(|expr| Body::lower_ast_nameless(ctxt, expr))
            .into();

        Self { value }
    }
}

impl<'db> AssocTypeGenericArg<'db> {
    fn lower_ast(ctxt: &mut FileLowerCtxt<'db>, ast: ast::AssocTypeGenericArg) -> Self {
        let name = IdentId::lower_token_partial(ctxt, ast.name());
        let mode = ast.mode().map(|mode| {
            if mode.is_mut() {
                TypeMode::Mut
            } else {
                TypeMode::Ref
            }
        });
        let ty = TypeId::lower_ast_partial(ctxt, ast.ty());
        Self { name, mode, ty }
    }
}

impl<'db> GenericParam<'db> {
    fn lower_ast(ctxt: &mut FileLowerCtxt<'db>, ast: ast::GenericParam) -> Self {
        match ast.kind() {
            ast::GenericParamKind::Type(type_param) => {
                TypeGenericParam::lower_ast(ctxt, type_param).into()
            }
            ast::GenericParamKind::Const(const_param) => {
                ConstGenericParam::lower_ast(ctxt, const_param).into()
            }
            // A type parameter of the `shape` kind.
            ast::GenericParamKind::Shape(shape_param) => TypeGenericParam {
                name: IdentId::lower_token_partial(ctxt, shape_param.name()),
                bounds: vec![TypeBound::Kind(Partial::Present(KindBound::Shape))],
                default_ty: None,
            }
            .into(),
            ast::GenericParamKind::Kind(_) => unreachable!("kind params are lowered separately"),
        }
    }
}

impl<'db> FuncParam<'db> {
    pub(super) fn lower_ast(
        ctxt: &mut FileLowerCtxt<'db>,
        ast: ast::FuncParam,
        idx: usize,
    ) -> Self {
        let has_mut_token = ast.mut_token().is_some();
        let mut is_mut = has_mut_token || ast.var_token().is_some();
        let is_ref = ast.ref_token().is_some();
        let is_own = ast.own_token().is_some();
        let is_maybe_mut = ast.maybe_mut_token().is_some();
        let is_label_suppressed = ast.is_label_suppressed();
        let name = if ast.spread_token().is_some() {
            Some(FuncParamName::Spread)
        } else if ast.pat().is_some() {
            Some(FuncParamName::Destructured(FuncParamName::destructured(
                ctxt.db(),
                idx,
            )))
        } else {
            ast.name().map(|ast| FuncParamName::lower_ast(ctxt, ast))
        };

        let name_is_self = name.is_some_and(|name| name.is_self(ctxt.db()));
        let self_ty_fallback = name_is_self && ast.ty().is_none();
        let receiver_prefixed_mode = if is_ref {
            Some(TypeMode::Ref)
        } else if is_own {
            Some(TypeMode::Own)
        } else if is_maybe_mut {
            Some(TypeMode::MaybeMut)
        } else {
            None
        };

        let ty = if self_ty_fallback {
            let fallback_self = TypeId::fallback_self_ty(ctxt.db());
            if is_ref {
                is_mut = false;
                Partial::Present(TypeId::new(
                    ctxt.db(),
                    TypeKind::Mode(TypeMode::Ref, Partial::Present(fallback_self)),
                ))
            } else if is_own {
                Partial::Present(TypeId::new(
                    ctxt.db(),
                    TypeKind::Mode(TypeMode::Own, Partial::Present(fallback_self)),
                ))
            } else if is_maybe_mut {
                Partial::Present(TypeId::new(
                    ctxt.db(),
                    TypeKind::Mode(TypeMode::MaybeMut, Partial::Present(fallback_self)),
                ))
            } else if has_mut_token {
                is_mut = false;
                Partial::Present(TypeId::new(
                    ctxt.db(),
                    TypeKind::Mode(TypeMode::Mut, Partial::Present(fallback_self)),
                ))
            } else {
                is_mut = false;
                Partial::Present(fallback_self)
            }
        } else {
            let base_ty = TypeId::lower_ast_partial(ctxt, ast.ty());
            if name_is_self && let Some(mode) = receiver_prefixed_mode {
                base_ty
                    .to_opt()
                    .map(|inner| {
                        TypeId::new(ctxt.db(), TypeKind::Mode(mode, Partial::Present(inner)))
                    })
                    .into()
            } else {
                base_ty
            }
        };

        let mode = match ty.to_opt().map(|ty| ty.data(ctxt.db())) {
            Some(TypeKind::Mode(TypeMode::Own, _)) => FuncParamMode::Own,
            Some(TypeKind::Mode(TypeMode::Mut, _)) => FuncParamMode::Mut,
            _ => FuncParamMode::View,
        };
        // `mut` before a name, which the parser reports, is taken as `var`
        // only where `var` is valid, so it is reported once.
        if has_mut_token && !name_is_self && mode != FuncParamMode::Own {
            is_mut = false;
        }

        Self {
            mode,
            is_mut,
            has_ref_prefix: is_ref,
            has_own_prefix: is_own,
            has_mut_prefix: has_mut_token,
            is_label_suppressed,
            name: name.into(),
            ty,
            self_ty_fallback,
        }
    }
}

impl<'db> WherePredicate<'db> {
    pub(super) fn lower_ast(ctxt: &mut FileLowerCtxt<'db>, ast: ast::WherePredicate) -> Self {
        let ty = TypeId::lower_ast_partial(ctxt, ast.ty());
        let bounds = ast
            .bounds()
            .map(|bounds| {
                bounds
                    .into_iter()
                    .map(|bound| TypeBound::lower_ast(ctxt, bound))
                    .collect()
            })
            .unwrap_or_default();
        Self { ty, bounds }
    }
}

impl<'db> TypeBound<'db> {
    pub(super) fn lower_ast(ctxt: &mut FileLowerCtxt<'db>, ast: ast::TypeBound) -> Self {
        if let Some(trait_bound) = ast.trait_bound() {
            let mode = match ast.mode_token().map(|token| token.kind()) {
                Some(SyntaxKind::MutKw) => ModeMarker::Mut,
                Some(SyntaxKind::MaybeMutKw) => ModeMarker::MaybeMut,
                _ => ModeMarker::None,
            };
            Self::Trait(TraitRefId::lower_ast(ctxt, trait_bound), mode)
        } else {
            Self::Kind(KindBound::lower_ast_opt(ctxt, ast.kind_bound()))
        }
    }
}

impl KindBound {
    fn lower_ast_opt(_ctxt: &mut FileLowerCtxt<'_>, ast: Option<ast::KindBound>) -> Partial<Self> {
        let Some(ast) = ast else {
            return Partial::Absent;
        };

        if let Some(abs) = ast.abs() {
            let lhs = KindBound::lower_ast_opt(_ctxt, abs.lhs())
                .to_opt()
                .map(Box::new)
                .into();

            let rhs = KindBound::lower_ast_opt(_ctxt, abs.rhs())
                .to_opt()
                .map(Box::new)
                .into();

            Partial::Present(KindBound::Abs(lhs, rhs))
        } else if let Some(mono) = ast.mono() {
            Partial::Present(match mono.ident() {
                Some(tok) if tok.text() == "Constraint" => KindBound::Constraint,
                Some(tok) if tok.text() == "shape" => KindBound::Shape,
                Some(tok) => KindBound::Param(tok.text().to_string()),
                None => KindBound::Mono,
            })
        } else {
            Partial::Absent
        }
    }
}

impl<'db> FuncParamName<'db> {
    fn lower_ast(ctxt: &mut FileLowerCtxt<'db>, ast: ast::FuncParamName) -> Self {
        match ast {
            ast::FuncParamName::Ident(name) => {
                FuncParamName::Ident(IdentId::lower_token(ctxt, name))
            }
            ast::FuncParamName::SelfParam(_) => FuncParamName::Ident(IdentId::make_self(ctxt.db())),
            ast::FuncParamName::Underscore(_) => FuncParamName::Underscore,
        }
    }
}
