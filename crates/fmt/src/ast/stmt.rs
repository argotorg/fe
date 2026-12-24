//! Formatting for statements and block expressions.

use pretty::DocAllocator;

use crate::RewriteContext;
use parser::ast::{self, AttrListOwner, StmtKind, prelude::AstNode};
use parser::syntax_kind::SyntaxKind;

use super::expr::{format_chain_with_prefix, is_chain};
use super::types::{Doc, ToDoc, TokenPiece, has_comment_tokens, token_doc};

impl ToDoc for ast::Stmt {
    fn to_doc<'a>(&self, ctx: &'a RewriteContext<'a>) -> Doc<'a> {
        match self.kind() {
            StmtKind::Let(let_stmt) => let_stmt.to_doc(ctx),
            StmtKind::For(for_stmt) => for_stmt.to_doc(ctx),
            StmtKind::While(while_stmt) => while_stmt.to_doc(ctx),
            StmtKind::Loop(loop_stmt) => loop_stmt.to_doc(ctx),
            StmtKind::Continue(continue_stmt) => continue_stmt.to_doc(ctx),
            StmtKind::Break(break_stmt) => break_stmt.to_doc(ctx),
            StmtKind::Return(ret) => ret.to_doc(ctx),
            StmtKind::Yield(yield_) => yield_.to_doc(ctx),
            StmtKind::Expr(expr_stmt) => expr_stmt.to_doc(ctx),
        }
    }
}

impl ToDoc for ast::LetStmt {
    fn to_doc<'a>(&self, ctx: &'a RewriteContext<'a>) -> Doc<'a> {
        let alloc = &ctx.alloc;
        if has_comment_tokens(self.syntax()) {
            return alloc.text(ctx.snippet(self.syntax().text_range()));
        }
        let keyword = if self.var_token().is_some() {
            "var"
        } else {
            "let"
        };

        let pat = match self.pat() {
            Some(p) => p.to_doc(ctx),
            None => return alloc.text(keyword),
        };

        let ty_doc = self
            .type_annotation()
            .map_or_else(|| alloc.nil(), |ty| alloc.text(": ").append(ty.to_doc(ctx)));
        let head = alloc
            .text(keyword)
            .append(alloc.text(" "))
            .append(pat)
            .append(ty_doc);

        let let_doc = match self.initializer() {
            Some(init) if is_chain(&init) => {
                // Use BlockDoc to handle the entire let statement as a unit
                format_chain_with_prefix(head.append(alloc.text(" = ")), &init, ctx)
            }
            Some(init) => head.append(alloc.text(" = ")).append(init.to_doc(ctx)),
            None => head,
        };
        match self.else_block() {
            Some(block) => let_doc
                .append(alloc.text(" else "))
                .append(block.to_doc(ctx)),
            None => let_doc,
        }
    }
}

impl ToDoc for ast::ForStmt {
    fn to_doc<'a>(&self, ctx: &'a RewriteContext<'a>) -> Doc<'a> {
        let alloc = &ctx.alloc;

        if !has_comment_tokens(self.syntax()) {
            let attrs = self
                .attr_list()
                .map_or_else(|| alloc.nil(), |attrs| attrs.to_doc(ctx));
            let pat = match self.pat() {
                Some(p) => p.to_doc(ctx),
                None => return attrs.append(alloc.text("for")),
            };
            let iterable = match self.iterable() {
                Some(i) => i.to_doc(ctx),
                None => return attrs.append(alloc.text("for ")).append(pat),
            };
            let header = attrs
                .append(alloc.text("for "))
                .append(pat)
                .append(alloc.text(" in "))
                .append(iterable);
            return match self.body() {
                Some(body) => header.append(alloc.text(" ")).append(body.to_doc(ctx)),
                None => header,
            };
        }

        let indent = ctx.config.indent_width as isize;
        let mut seen_pat = false;
        let mut expr_count = 0usize;

        token_doc(
            ctx,
            self.syntax(),
            indent,
            |node| {
                if let Some(attrs) = ast::AttrList::cast(node.clone()) {
                    return Some(TokenPiece::new(attrs.to_doc(ctx)));
                }

                if !seen_pat && let Some(pat) = ast::Pat::cast(node.clone()) {
                    seen_pat = true;
                    return Some(TokenPiece::new(pat.to_doc(ctx)));
                }

                let expr = ast::Expr::cast(node)?;
                expr_count += 1;
                let piece = TokenPiece::new(expr.to_doc(ctx));
                Some(if expr_count == 1 {
                    piece.space_after()
                } else {
                    piece
                })
            },
            |token| match token.kind() {
                SyntaxKind::ForKw => Some(TokenPiece::new(alloc.text("for")).space_after()),
                SyntaxKind::InKw => Some(TokenPiece::new(alloc.text("in")).spaces()),
                _ => None,
            },
        )
    }
}

impl ToDoc for ast::WhileStmt {
    fn to_doc<'a>(&self, ctx: &'a RewriteContext<'a>) -> Doc<'a> {
        let alloc = &ctx.alloc;

        if !has_comment_tokens(self.syntax()) {
            let cond = match self.cond() {
                Some(c) => c.to_doc(ctx),
                None => return alloc.text("while"),
            };
            let body = match self.body() {
                Some(b) => b.to_doc(ctx),
                None => return alloc.text("while ").append(cond),
            };

            return alloc
                .text("while ")
                .append(cond)
                .append(alloc.text(" "))
                .append(body);
        }

        let indent = ctx.config.indent_width as isize;
        let mut expr_count = 0usize;

        token_doc(
            ctx,
            self.syntax(),
            indent,
            |node| {
                if let Some(expr) = ast::Expr::cast(node) {
                    expr_count += 1;
                    let piece = TokenPiece::new(expr.to_doc(ctx));
                    return Some(if expr_count == 1 {
                        piece.space_after()
                    } else {
                        piece
                    });
                }
                None
            },
            |token| match token.kind() {
                SyntaxKind::WhileKw => Some(TokenPiece::new(alloc.text("while")).space_after()),
                _ => None,
            },
        )
    }
}

impl ToDoc for ast::LoopStmt {
    fn to_doc<'a>(&self, ctx: &'a RewriteContext<'a>) -> Doc<'a> {
        let alloc = &ctx.alloc;

        if !has_comment_tokens(self.syntax()) {
            return match self.body() {
                Some(body) => alloc.text("loop ").append(body.to_doc(ctx)),
                None => alloc.text("loop"),
            };
        }

        token_doc(
            ctx,
            self.syntax(),
            ctx.config.indent_width as isize,
            |node| ast::Expr::cast(node).map(|expr| TokenPiece::new(expr.to_doc(ctx))),
            |token| match token.kind() {
                SyntaxKind::LoopKw => Some(TokenPiece::new(alloc.text("loop")).space_after()),
                _ => None,
            },
        )
    }
}

impl ToDoc for ast::ContinueStmt {
    fn to_doc<'a>(&self, ctx: &'a RewriteContext<'a>) -> Doc<'a> {
        ctx.alloc.text("continue")
    }
}

impl ToDoc for ast::BreakStmt {
    fn to_doc<'a>(&self, ctx: &'a RewriteContext<'a>) -> Doc<'a> {
        ctx.alloc.text("break")
    }
}

impl ToDoc for ast::ReturnStmt {
    fn to_doc<'a>(&self, ctx: &'a RewriteContext<'a>) -> Doc<'a> {
        let alloc = &ctx.alloc;

        let expr_doc = self.expr().map_or_else(
            || alloc.nil(),
            |expr| alloc.text(" ").append(expr.to_doc(ctx)),
        );

        alloc.text("return").append(expr_doc)
    }
}

impl ToDoc for ast::YieldStmt {
    fn to_doc<'a>(&self, ctx: &'a RewriteContext<'a>) -> Doc<'a> {
        let alloc = &ctx.alloc;
        let expr_doc = self.expr().map_or_else(
            || alloc.nil(),
            |expr| alloc.text(" ").append(expr.to_doc(ctx)),
        );
        alloc.text("yield").append(expr_doc)
    }
}

impl ToDoc for ast::ExprStmt {
    fn to_doc<'a>(&self, ctx: &'a RewriteContext<'a>) -> Doc<'a> {
        match self.expr() {
            Some(e) => e.to_doc(ctx),
            None => ctx.alloc.nil(),
        }
    }
}
