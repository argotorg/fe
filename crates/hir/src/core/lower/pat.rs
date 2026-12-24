use parser::ast::{self, GenericArgsOwner, prelude::AstNode};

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
                let marker = pattern_marker(path_ast.syntax());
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
                let Some(val) = ctxt.f_ctxt.lookup_quote_hole(hole.syntax().text_range()) else {
                    ctxt.f_ctxt
                        .report_generation_error("pattern splice outside its quotation");
                    return ctxt.push_missing_pat();
                };
                let id = ctxt.lower_frozen_pat_hole(&val);
                let marker = pattern_marker(hole.syntax());
                if marker != BindingMarker::Plain {
                    use crate::hir_def::Partial;
                    let db = ctxt.f_ctxt.db();
                    match &mut ctxt.pats[id] {
                        Partial::Present(Pat::Path(Partial::Present(path), current))
                            if path.as_ident(db).is_some() && *current == BindingMarker::Plain =>
                        {
                            *current = marker
                        }
                        _ => ctxt
                            .f_ctxt
                            .report_generation_error("binding marker requires an unmarked name"),
                    }
                }
                return id;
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
        let mark_var =
            is_var || matches!(ast.kind(), ast::PatKind::Path(p) if p.mut_token().is_some());
        let spliced = matches!(ast.kind(), ast::PatKind::QuoteHole(_));
        let id = Pat::lower_ast(ctxt, ast);
        if mark_var {
            use crate::hir_def::Partial;
            let db = ctxt.f_ctxt.db();
            match &mut ctxt.pats[id] {
                Partial::Present(Pat::Path(Partial::Present(path), marker))
                    if !spliced || path.as_ident(db).is_some() =>
                {
                    *marker = BindingMarker::Var
                }
                _ if spliced => ctxt
                    .f_ctxt
                    .report_generation_error("var requires a single binding name"),
                _ => {}
            }
        }
        id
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
        ctxt.record_fields
            .insert(pat, ast::SyntaxNodePtr::new(ast.syntax()));
        RecordPatField { label, pat }
    }
}

fn pattern_marker(node: &parser::SyntaxNode) -> BindingMarker {
    use parser::SyntaxKind;
    node.children_with_tokens()
        .find_map(|child| match child.kind() {
            SyntaxKind::MutKw => Some(BindingMarker::Mut),
            SyntaxKind::MaybeMutKw => Some(BindingMarker::MaybeMut),
            SyntaxKind::RefKw => Some(BindingMarker::Ref),
            SyntaxKind::VarKw => Some(BindingMarker::Var),
            _ => None,
        })
        .unwrap_or(BindingMarker::Plain)
}
