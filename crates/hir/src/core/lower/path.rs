use crate::core::hir_def::{
    GenericArgListId, IdentId, Partial, PathId, PathKind, TraitRefId, TypeId,
};
use common::generation::FrozenHoleValue;
use parser::{
    SyntaxKind,
    ast::{self, GenericArgsOwner, prelude::AstNode},
};

use super::FileLowerCtxt;

impl<'db> PathId<'db> {
    pub(super) fn lower_ast(ctxt: &mut FileLowerCtxt<'db>, ast: ast::Path) -> Self {
        let db = ctxt.db();
        let quote_origin = ctxt.active_quote_origin();
        let segs: Vec<_> = ast.into_iter().collect();
        // A path beginning with an `Ident` hole (or `super::...::${id}`) resolves
        // at the destination module's ordinary use scope (SPEC §3.2).
        let starts_with_destination_hole = segs
            .iter()
            .find(|seg| !matches!(seg.kind(), Some(ast::PathSegmentKind::Super(_))))
            .is_some_and(|seg| seg.kind().is_none());
        let effective_origin = if starts_with_destination_hole {
            None
        } else {
            quote_origin
        };

        let mut path: Option<Self> = None;
        for seg in segs {
            let seg_origin = if path.is_none() {
                effective_origin
            } else {
                None
            };
            match seg.kind() {
                Some(ast::PathSegmentKind::QualifiedType(qualified)) => {
                    let type_ = TypeId::lower_ast_partial(ctxt, qualified.ty());
                    let trait_ = TraitRefId::lower_ast_partial(ctxt, qualified.trait_qualifier());

                    if let (Partial::Present(type_), Partial::Present(trait_)) = (type_, trait_) {
                        let kind = PathKind::QualifiedType { type_, trait_ };
                        path = Some(Self::new_quoted(db, kind, path, seg_origin));
                    } else {
                        path = Some(Self::new_quoted(
                            db,
                            PathKind::Ident {
                                ident: Partial::Absent,
                                generic_args: GenericArgListId::none(db),
                            },
                            path,
                            seg_origin,
                        ));
                    }
                }
                Some(ast::PathSegmentKind::Type(ty)) => {
                    let type_ = TypeId::lower_ast_partial(ctxt, Some(ty));
                    if let Partial::Present(type_) = type_ {
                        path = Some(Self::new(db, PathKind::Type(type_), path));
                    } else {
                        path = Some(Self::new(
                            db,
                            PathKind::Ident {
                                ident: Partial::Absent,
                                generic_args: GenericArgListId::none(db),
                            },
                            path,
                        ));
                    }
                }
                Some(seg_kind) => {
                    let generic_args = GenericArgListId::lower_ast_opt(ctxt, seg.generic_args());
                    if path.is_none()
                        && effective_origin.is_some()
                        && let ast::PathSegmentKind::Ident(ident_tok) = &seg_kind
                        && let Some(captured_ty) = ctxt.lookup_quote_capture(
                            ident_tok.text(),
                            super::generated::CaptureDomain::Type,
                        )
                        && let Some(bound) =
                            ctxt.lower_frozen_ty_as_path_segment(&captured_ty, generic_args)
                    {
                        path = Some(bound);
                        continue;
                    }
                    let ident = match seg_kind {
                        ast::PathSegmentKind::Ingot(_) => Some(IdentId::make_ingot(db)),
                        ast::PathSegmentKind::Super(_) => Some(IdentId::make_super(db)),
                        ast::PathSegmentKind::SelfTy(_) => Some(IdentId::make_self_ty(db)),
                        ast::PathSegmentKind::Self_(_) => Some(IdentId::make_self(db)),
                        ast::PathSegmentKind::Ident(ident) => {
                            Some(IdentId::lower_token(ctxt, ident))
                        }
                        ast::PathSegmentKind::QualifiedType(_) | ast::PathSegmentKind::Type(_) => {
                            unreachable!()
                        }
                    }
                    .into();

                    let kind = PathKind::Ident {
                        ident,
                        generic_args,
                    };

                    path = Some(Self::new_quoted(db, kind, path, seg_origin));
                }
                None => {
                    let generic_args = GenericArgListId::lower_ast_opt(ctxt, seg.generic_args());
                    let hole_ident = seg
                        .syntax()
                        .children()
                        .find(|n| n.kind() == SyntaxKind::QuoteHole)
                        .and_then(|n| ctxt.lookup_quote_hole(n.text_range()))
                        .and_then(|val| match val {
                            FrozenHoleValue::Ident(id) => Some(IdentId::new(db, id.spelling)),
                            _ => None,
                        });
                    let kind = PathKind::Ident {
                        ident: hole_ident.into(),
                        generic_args,
                    };
                    // A path segment coming from an `Ident` hole resolves at the
                    // destination module's scope (SPEC §3.2).
                    let hole_origin = if path.is_none() { None } else { seg_origin };
                    path = Some(Self::new_quoted(db, kind, path, hole_origin));
                }
            }
        }

        path.expect("ast::Path must contain at least 1 segment")
    }

    pub(super) fn lower_ast_partial(
        ctxt: &mut FileLowerCtxt<'db>,
        ast: Option<ast::Path>,
    ) -> Partial<Self> {
        ast.map(|ast| Self::lower_ast(ctxt, ast)).into()
    }
}
