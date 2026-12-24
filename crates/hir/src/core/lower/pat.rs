use parser::ast::{self, GenericArgsOwner};

use super::body::BodyCtxt;
use crate::{
    hir_def::{LitKind, PathId, pat::*},
    span::HirOrigin,
};

impl<'db> Pat<'db> {
    pub(super) fn lower_ast(ctxt: &mut BodyCtxt<'_, 'db>, ast: ast::Pat) -> PatId {
        let pat = match &ast.kind() {
            ast::PatKind::WildCard(_) => Pat::WildCard,

            ast::PatKind::Rest(_) => Pat::Rest,

            ast::PatKind::Lit(lit_pat) => {
                let lit_kind = lit_pat
                    .lit()
                    .and_then(|lit| LitKind::lower_ast(ctxt.f_ctxt, lit))
                    .into();
                Pat::Lit(lit_kind)
            }

            ast::PatKind::Tuple(tup) => {
                let elems = match tup.elems() {
                    Some(elems) => elems.iter().map(|pat| Pat::lower_ast(ctxt, pat)).collect(),
                    None => vec![],
                };
                Pat::Tuple(elems)
            }

            ast::PatKind::Path(path_ast) => {
                let is_single_ident = path_ast.path().is_some_and(|p| {
                    let mut segs = p.into_iter();
                    matches!(
                        (segs.next(), segs.next()),
                        (Some(seg), None)
                            if seg.generic_args().is_none()
                                && matches!(seg.kind(), Some(ast::PathSegmentKind::Ident(_)))
                    )
                });
                if is_single_ident {
                    ctxt.f_ctxt.quote_capture_paused += 1;
                }
                let path = PathId::lower_ast_partial(ctxt.f_ctxt, path_ast.path());
                if is_single_ident {
                    ctxt.f_ctxt.quote_capture_paused -= 1;
                }
                let marker = if path_ast.mut_token().is_some() {
                    BindingMarker::Mut
                } else if path_ast.maybe_mut_token().is_some() {
                    BindingMarker::MaybeMut
                } else if path_ast.ref_token().is_some() {
                    BindingMarker::Ref
                } else if path_ast.var_token().is_some() {
                    BindingMarker::Var
                } else {
                    BindingMarker::Plain
                };
                Pat::Path(path, marker)
            }

            ast::PatKind::PathTuple(path_tup) => {
                let path = PathId::lower_ast_partial(ctxt.f_ctxt, path_tup.path());
                let elems = match path_tup.elems() {
                    Some(elems) => elems.iter().map(|pat| Pat::lower_ast(ctxt, pat)).collect(),
                    None => vec![],
                };
                Pat::PathTuple(path, elems)
            }

            ast::PatKind::Record(record) => {
                use parser::ast::prelude::AstNode;
                let path = PathId::lower_ast_partial(ctxt.f_ctxt, record.path());
                let mut fields = Vec::new();
                if let Some(field_list) = record.fields() {
                    for child in field_list.syntax().children() {
                        if let Some(hole) = ast::QuoteHole::cast(child.clone()) {
                            if let Some(common::generation::FrozenHoleValue::Code(code)) =
                                ctxt.f_ctxt.lookup_quote_hole(hole.syntax().text_range())
                            {
                                ctxt.lower_frozen_pat_fields_into(&code, &mut fields);
                            }
                        } else if let Some(f) = ast::RecordPatField::cast(child) {
                            fields.push(RecordPatField::lower_ast(ctxt, &f));
                        }
                    }
                }
                Pat::Record(path, fields)
            }

            ast::PatKind::Or(or) => {
                let lhs = Self::lower_ast_opt(ctxt, or.lhs());
                let rhs = Self::lower_ast_opt(ctxt, or.rhs());
                Pat::Or(lhs, rhs)
            }
            ast::PatKind::QuoteHole(hole) => {
                use parser::ast::prelude::AstNode;
                if let Some(val) = ctxt.f_ctxt.lookup_quote_hole(hole.syntax().text_range()) {
                    return ctxt.lower_frozen_pat_hole(&val);
                }
                Pat::WildCard
            }
        };

        ctxt.push_pat(pat, HirOrigin::raw(&ast))
    }

    /// Lowers the pattern of a `let`, or of a `var` that marks its name
    /// `var`; so does `let mut x`, which the parser reports.
    pub(super) fn lower_let_ast(
        ctxt: &mut BodyCtxt<'_, 'db>,
        ast: Option<ast::Pat>,
        is_var: bool,
    ) -> PatId {
        let Some(ast) = ast else {
            return ctxt.push_missing_pat();
        };
        if let ast::PatKind::Path(path_ast) = ast.kind()
            && (is_var || path_ast.mut_token().is_some())
        {
            let is_single_ident = path_ast.path().is_some_and(|p| {
                let mut segs = p.into_iter();
                matches!(
                    (segs.next(), segs.next()),
                    (Some(seg), None)
                        if seg.generic_args().is_none()
                            && matches!(seg.kind(), Some(ast::PathSegmentKind::Ident(_)))
                )
            });
            if is_single_ident {
                ctxt.f_ctxt.quote_capture_paused += 1;
            }
            let path = PathId::lower_ast_partial(ctxt.f_ctxt, path_ast.path());
            if is_single_ident {
                ctxt.f_ctxt.quote_capture_paused -= 1;
            }
            return ctxt.push_pat(Pat::Path(path, BindingMarker::Var), HirOrigin::raw(&ast));
        }
        Pat::lower_ast(ctxt, ast)
    }

    pub(super) fn lower_ast_opt(ctxt: &mut BodyCtxt<'_, 'db>, ast: Option<ast::Pat>) -> PatId {
        if let Some(ast) = ast {
            Pat::lower_ast(ctxt, ast)
        } else {
            ctxt.push_missing_pat()
        }
    }
}

impl<'db> RecordPatField<'db> {
    pub(super) fn lower_ast(
        ctxt: &mut BodyCtxt<'_, 'db>,
        ast: &ast::RecordPatField,
    ) -> RecordPatField<'db> {
        let label = super::item::lower_declared_name(ctxt.f_ctxt, ast.name(), ast.name_hole());
        let pat = ast
            .pat()
            .map(|pat| Pat::lower_ast(ctxt, pat))
            .unwrap_or_else(|| ctxt.push_missing_pat());
        RecordPatField { label, pat }
    }
}
