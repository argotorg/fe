//! Formatting for types, paths, generics, and type-related constructs.

use pretty::{DocAllocator, DocBuilder, RcAllocator};

use crate::RewriteContext;
use parser::ast::{
    self, GenericArgKind, GenericArgsOwner, GenericParamKind, TypeKind, prelude::AstNode,
};
use parser::syntax_kind::SyntaxKind;
use parser::syntax_node::NodeOrToken;

/// Type alias for the document builder type used throughout formatting.
pub type Doc<'a> = DocBuilder<'a, RcAllocator, ()>;

/// Extension trait for converting AST nodes to pretty documents.
pub trait ToDoc {
    fn to_doc<'a>(&self, ctx: &'a RewriteContext<'a>) -> Doc<'a>;
}

/// Helper to intersperse documents with a separator.
pub fn intersperse<'a>(
    alloc: &'a RcAllocator,
    docs: impl IntoIterator<Item = Doc<'a>>,
    sep: Doc<'a>,
) -> Doc<'a> {
    alloc.intersperse(docs, sep)
}

/// Creates a Rust-style block format for delimited lists.
///
/// When flat (non-spaced): `(item1, item2)` (e.g., for parens/brackets)
/// When flat (spaced): `{ item1, item2 }` (e.g., for braces)
/// When broken:
/// ```text
/// open
///     item1,
///     item2,
/// close
/// ```
///
/// The `trailing_comma` parameter controls whether a trailing comma is added
/// when the list is broken across multiple lines.
pub fn block_list<'a>(
    ctx: &'a RewriteContext<'a>,
    open: &'a str,
    close: &'a str,
    items: Vec<Doc<'a>>,
    indent: isize,
    trailing_comma: bool,
) -> Doc<'a> {
    block_list_inner(ctx, open, close, items, indent, trailing_comma, false)
}

/// Like `block_list`, but adds spaces inside delimiters when rendered flat.
/// Use this for brace-delimited lists like `{ x, y }`.
pub fn block_list_spaced<'a>(
    ctx: &'a RewriteContext<'a>,
    open: &'a str,
    close: &'a str,
    items: Vec<Doc<'a>>,
    indent: isize,
    trailing_comma: bool,
) -> Doc<'a> {
    block_list_inner(ctx, open, close, items, indent, trailing_comma, true)
}

pub fn singleton_tuple<'a>(
    ctx: &'a RewriteContext<'a>,
    open: &'a str,
    close: &'a str,
    item: Doc<'a>,
) -> Doc<'a> {
    let alloc = &ctx.alloc;
    alloc
        .text(open)
        .append(item)
        .append(alloc.text(","))
        .append(alloc.text(close))
}

macro_rules! block_list_auto_impl {
    ($name:ident, $mk:ident) => {
        pub fn $name<'a, T: ToDoc>(
            ctx: &'a RewriteContext<'a>,
            syntax: &parser::SyntaxNode,
            open: &'a str,
            close: &'a str,
            cast_fn: impl Fn(parser::SyntaxNode) -> Option<T>,
            indent: isize,
            trailing_comma: bool,
        ) -> Doc<'a> {
            if has_comment_tokens(syntax) {
                block_list_with_comments(ctx, syntax, open, close, cast_fn, indent, trailing_comma)
            } else {
                let items: Vec<_> = syntax
                    .children()
                    .filter_map(cast_fn)
                    .map(|item| item.to_doc(ctx))
                    .collect();
                $mk(ctx, open, close, items, indent, trailing_comma)
            }
        }
    };
}
block_list_auto_impl!(block_list_auto, block_list);
block_list_auto_impl!(block_list_spaced_auto, block_list_spaced);

pub fn has_comment_tokens(syntax: &parser::SyntaxNode) -> bool {
    syntax.children_with_tokens().any(|child| {
        matches!(
            child,
            NodeOrToken::Token(t) if matches!(t.kind(), SyntaxKind::Comment | SyntaxKind::DocComment)
        )
    })
}

pub(crate) fn hardlines<'a>(alloc: &'a RcAllocator, count: usize) -> Doc<'a> {
    let doc = alloc.hardline();
    if count >= 2 {
        doc.append(alloc.hardline())
    } else {
        doc
    }
}

/// A `//` comment that stays on the line of the code it follows. It has no
/// width in the layout, so a long comment does not break that code.
pub(crate) fn trailing_comment<'a>(alloc: &'a RcAllocator, comment: &'a str) -> Doc<'a> {
    // `alloc.text` already wraps non-ASCII text in `RenderLen`, which cannot be nested.
    let zero_width = |text| {
        let text = pretty::Doc::BorrowedText(text);
        DocBuilder(alloc, pretty::Doc::RenderLen(0, text.into()).into())
    };
    zero_width(" ").append(zero_width(comment))
}

pub(crate) fn newline_count(text: &str) -> usize {
    text.bytes().filter(|b| *b == b'\n').count()
}

#[derive(Clone)]
pub(crate) struct TokenPiece<'a> {
    pub doc: Doc<'a>,
    pub space_before: bool,
    pub space_after: bool,
    pub nest: bool,
}

impl<'a> TokenPiece<'a> {
    pub fn new(doc: Doc<'a>) -> Self {
        Self {
            doc,
            space_before: false,
            space_after: false,
            nest: true,
        }
    }

    pub fn spaces(mut self) -> Self {
        self.space_before = true;
        self.space_after = true;
        self
    }
    pub fn space_before(mut self) -> Self {
        self.space_before = true;
        self
    }
    pub fn space_after(mut self) -> Self {
        self.space_after = true;
        self
    }
    pub fn no_nest(mut self) -> Self {
        self.nest = false;
        self
    }
}

struct TokenDocBuilder<'a> {
    ctx: &'a RewriteContext<'a>,
    indent: isize,
    doc: Doc<'a>,
    pending_newlines: usize,
    needs_space: bool,
    needs_line_break: bool,
    is_start: bool,
}

impl<'a> TokenDocBuilder<'a> {
    fn new(ctx: &'a RewriteContext<'a>, indent: isize) -> Self {
        let alloc = &ctx.alloc;
        Self {
            ctx,
            indent,
            doc: alloc.nil(),
            pending_newlines: 0,
            needs_space: false,
            needs_line_break: false,
            is_start: true,
        }
    }

    fn append(&mut self, doc: Doc<'a>) {
        let alloc = &self.ctx.alloc;
        self.doc = std::mem::replace(&mut self.doc, alloc.nil()).append(doc);
    }

    fn bump_newlines(&mut self, token: &parser::SyntaxToken) {
        // The parent document owns the separator before this node.
        if !self.is_start {
            self.pending_newlines += newline_count(self.ctx.snippet(token.text_range()));
        }
    }

    fn push_piece(&mut self, piece: TokenPiece<'a>) {
        let alloc = &self.ctx.alloc;

        if self.pending_newlines > 0 || self.needs_line_break {
            let doc = hardlines(alloc, self.pending_newlines).append(piece.doc);
            self.append(if piece.nest {
                doc.nest(self.indent)
            } else {
                doc
            });
            self.pending_newlines = 0;
        } else {
            if !self.is_start && (self.needs_space || piece.space_before) {
                self.append(alloc.text(" "));
            }
            self.append(piece.doc);
        }

        self.needs_space = piece.space_after;
        self.needs_line_break = false;
        self.is_start = false;
    }

    fn push_comment(&mut self, token: &parser::SyntaxToken) {
        let alloc = &self.ctx.alloc;
        let comment = self.ctx.snippet(token.text_range()).trim_end();
        let is_line_comment = comment.starts_with("//");
        self.push_piece(TokenPiece {
            doc: alloc.text(comment),
            space_before: true,
            space_after: !is_line_comment,
            nest: true,
        });
        self.needs_line_break = is_line_comment;
    }

    fn finish(self) -> Doc<'a> {
        self.doc
    }
}

pub(crate) fn token_doc<'a>(
    ctx: &'a RewriteContext<'a>,
    syntax: &parser::SyntaxNode,
    indent: isize,
    node_piece: impl FnMut(parser::SyntaxNode) -> Option<TokenPiece<'a>>,
    token_piece: impl FnMut(parser::SyntaxToken) -> Option<TokenPiece<'a>>,
) -> Doc<'a> {
    token_doc_inner(ctx, syntax, indent, None, node_piece, token_piece).0
}

pub(crate) fn token_doc_until_token<'a>(
    ctx: &'a RewriteContext<'a>,
    syntax: &parser::SyntaxNode,
    indent: isize,
    stop_kind: SyntaxKind,
    node_piece: impl FnMut(parser::SyntaxNode) -> Option<TokenPiece<'a>>,
    token_piece: impl FnMut(parser::SyntaxToken) -> Option<TokenPiece<'a>>,
) -> (Doc<'a>, bool) {
    token_doc_inner(
        ctx,
        syntax,
        indent,
        Some(stop_kind),
        node_piece,
        token_piece,
    )
}

fn token_doc_inner<'a>(
    ctx: &'a RewriteContext<'a>,
    syntax: &parser::SyntaxNode,
    indent: isize,
    stop_kind: Option<SyntaxKind>,
    mut node_piece: impl FnMut(parser::SyntaxNode) -> Option<TokenPiece<'a>>,
    mut token_piece: impl FnMut(parser::SyntaxToken) -> Option<TokenPiece<'a>>,
) -> (Doc<'a>, bool) {
    let mut builder = TokenDocBuilder::new(ctx, indent);
    let alloc = &ctx.alloc;

    for child in syntax.children_with_tokens() {
        match child {
            NodeOrToken::Node(node) => {
                if let Some(piece) = node_piece(node) {
                    builder.push_piece(piece);
                }
            }
            NodeOrToken::Token(token) => {
                if stop_kind.is_some_and(|kind| token.kind() == kind) {
                    let ends_with_newline = builder.pending_newlines > 0;
                    if ends_with_newline {
                        builder.append(hardlines(alloc, builder.pending_newlines));
                        builder.pending_newlines = 0;
                    }
                    return (builder.finish(), ends_with_newline);
                }

                match token.kind() {
                    SyntaxKind::Newline => builder.bump_newlines(&token),
                    SyntaxKind::WhiteSpace => {}
                    SyntaxKind::Comment | SyntaxKind::DocComment => builder.push_comment(&token),
                    _ => {
                        if let Some(piece) = token_piece(token.clone()) {
                            builder.push_piece(piece);
                        } else {
                            let text = ctx.token(&token);
                            if !text.is_empty() {
                                builder.push_piece(TokenPiece::new(ctx.alloc.text(text)));
                            }
                        }
                    }
                }
            }
        }
    }

    (builder.finish(), false)
}

fn colon_plus_list_with_comments<'a, T: ToDoc>(
    ctx: &'a RewriteContext<'a>,
    syntax: &parser::SyntaxNode,
    cast_fn: impl Fn(parser::SyntaxNode) -> Option<T>,
    indent: isize,
) -> Doc<'a> {
    let alloc = &ctx.alloc;

    let mut doc = alloc.nil();
    let mut pending_newlines = 0usize;
    let mut needs_space = false;

    for child in syntax.children_with_tokens() {
        match child {
            NodeOrToken::Node(node) => {
                let Some(elem) = cast_fn(node) else {
                    continue;
                };

                if pending_newlines > 0 {
                    doc = doc.append(
                        hardlines(alloc, pending_newlines)
                            .append(elem.to_doc(ctx))
                            .nest(indent),
                    );
                    pending_newlines = 0;
                } else {
                    if needs_space {
                        doc = doc.append(alloc.text(" "));
                    }
                    doc = doc.append(elem.to_doc(ctx));
                }
                needs_space = false;
            }
            NodeOrToken::Token(token) => match token.kind() {
                SyntaxKind::Newline => {
                    pending_newlines += newline_count(ctx.snippet(token.text_range()));
                }
                SyntaxKind::WhiteSpace => {}
                SyntaxKind::Colon => {
                    doc = doc.append(alloc.text(":"));
                    needs_space = true;
                }
                SyntaxKind::Plus => {
                    if pending_newlines > 0 {
                        doc = doc.append(
                            hardlines(alloc, pending_newlines)
                                .append(alloc.text("+"))
                                .nest(indent),
                        );
                        pending_newlines = 0;
                    } else {
                        doc = doc.append(alloc.text(" +"));
                    }
                    needs_space = true;
                }
                SyntaxKind::Comment | SyntaxKind::DocComment => {
                    let comment = ctx.snippet(token.text_range()).trim_end();
                    let is_line_comment = comment.starts_with("//");
                    let comment_text = alloc.text(comment);
                    if pending_newlines > 0 {
                        doc = doc.append(
                            hardlines(alloc, pending_newlines)
                                .append(comment_text)
                                .nest(indent),
                        );
                        pending_newlines = 0;
                    } else {
                        doc = doc.append(alloc.text(" ")).append(comment_text);
                    }
                    needs_space = !is_line_comment;
                }
                _ => {}
            },
        }
    }

    doc
}

pub fn block_list_with_comments<'a, T: ToDoc>(
    ctx: &'a RewriteContext<'a>,
    syntax: &parser::SyntaxNode,
    open: &'a str,
    close: &'a str,
    cast_fn: impl Fn(parser::SyntaxNode) -> Option<T>,
    indent: isize,
    trailing_comma: bool,
) -> Doc<'a> {
    let alloc = &ctx.alloc;

    struct Entry<'a> {
        doc: Doc<'a>,
        blank_line_before: bool,
        is_element: bool,
        /// A `//` comment that follows the element on its own line, kept there.
        trailing_comment: Option<&'a str>,
    }

    let mut entries: Vec<Entry<'a>> = Vec::new();
    let mut pending_newlines = 0usize;

    for child in syntax.children_with_tokens() {
        match child {
            NodeOrToken::Node(node) => {
                let Some(elem) = cast_fn(node) else {
                    continue;
                };
                entries.push(Entry {
                    doc: elem.to_doc(ctx),
                    blank_line_before: pending_newlines >= 2,
                    is_element: true,
                    trailing_comment: None,
                });
                pending_newlines = 0;
            }
            NodeOrToken::Token(token) => match token.kind() {
                SyntaxKind::Newline => {
                    pending_newlines += newline_count(ctx.snippet(token.text_range()));
                }
                SyntaxKind::WhiteSpace => {}
                SyntaxKind::Comment | SyntaxKind::DocComment => {
                    let text = ctx.snippet(token.text_range()).trim_end();
                    if pending_newlines == 0
                        && token.kind() == SyntaxKind::Comment
                        && let Some(prev) = entries.last_mut()
                        && prev.is_element
                        && prev.trailing_comment.is_none()
                    {
                        prev.trailing_comment = Some(text);
                        continue;
                    }
                    entries.push(Entry {
                        doc: alloc.text(text),
                        blank_line_before: pending_newlines >= 2,
                        is_element: false,
                        trailing_comment: None,
                    });
                    pending_newlines = 0;
                }
                _ => {}
            },
        }
    }

    if entries.is_empty() {
        return alloc.text(format!("{open}{close}"));
    }

    let last_element_idx = entries.iter().rposition(|e| e.is_element);

    let mut inner = alloc.nil();
    for (idx, entry) in entries.into_iter().enumerate() {
        inner = inner.append(hardlines(
            alloc,
            if entry.blank_line_before { 2 } else { 1 },
        ));
        let doc = if entry.is_element && (trailing_comma || last_element_idx != Some(idx)) {
            entry.doc.append(alloc.text(","))
        } else {
            entry.doc
        };
        let doc = match entry.trailing_comment {
            Some(comment) => doc.append(alloc.text(" ")).append(alloc.text(comment)),
            None => doc,
        };
        inner = inner.append(doc);
    }

    alloc
        .text(open)
        .append(inner.nest(indent))
        .append(alloc.hardline())
        .append(alloc.text(close))
}

fn block_list_inner<'a>(
    ctx: &'a RewriteContext<'a>,
    open: &'a str,
    close: &'a str,
    items: Vec<Doc<'a>>,
    indent: isize,
    trailing_comma: bool,
    spaced: bool,
) -> Doc<'a> {
    let alloc = &ctx.alloc;

    if items.is_empty() {
        return alloc.text(format!("{open}{close}"));
    }

    let sep = alloc.text(",").append(alloc.line());
    let inner = intersperse(alloc, items, sep);

    let trailing = if trailing_comma {
        alloc.text(",").flat_alt(alloc.nil())
    } else {
        alloc.nil()
    };

    // For spaced variant, use line() which renders as space when flat
    // For non-spaced variant, use line_() which renders as empty when flat
    let break_token = if spaced { alloc.line() } else { alloc.line_() };

    alloc
        .text(open)
        .append(
            break_token
                .clone()
                .append(inner)
                .append(trailing)
                .nest(indent),
        )
        .append(break_token)
        .append(alloc.text(close))
        .group()
}

impl ToDoc for ast::GenericParamList {
    fn to_doc<'a>(&self, ctx: &'a RewriteContext<'a>) -> Doc<'a> {
        let indent = ctx.config.indent_width as isize;
        block_list_auto(
            ctx,
            self.syntax(),
            "<",
            ">",
            ast::GenericParam::cast,
            indent,
            true,
        )
    }
}

impl ToDoc for ast::GenericParam {
    fn to_doc<'a>(&self, ctx: &'a RewriteContext<'a>) -> Doc<'a> {
        match self.kind() {
            GenericParamKind::Type(ty_param) => ty_param.to_doc(ctx),
            GenericParamKind::Const(const_param) => const_param.to_doc(ctx),
            GenericParamKind::Shape(shape_param) => {
                let alloc = &ctx.alloc;
                let name = super::items::declared_name_doc(
                    ctx,
                    shape_param.name(),
                    shape_param.name_hole(),
                );
                alloc.text("shape ").append(name)
            }
            GenericParamKind::Kind(kind_param) => token_doc(
                ctx,
                kind_param.syntax(),
                ctx.config.indent_width as isize,
                |node| ast::QuoteHole::cast(node).map(|hole| TokenPiece::new(hole.to_doc(ctx))),
                |token| Some(TokenPiece::new(ctx.alloc.text(ctx.token(&token))).space_after()),
            ),
        }
    }
}

impl ToDoc for ast::TypeGenericParam {
    fn to_doc<'a>(&self, ctx: &'a RewriteContext<'a>) -> Doc<'a> {
        let alloc = &ctx.alloc;

        let name = super::items::declared_name_doc(ctx, self.name(), self.name_hole());

        let bounds = self.bounds().map_or_else(|| alloc.nil(), |b| b.to_doc(ctx));

        let default = self.default_ty().map_or_else(
            || alloc.nil(),
            |ty| alloc.text(" = ").append(ty.to_doc(ctx)),
        );

        name.append(bounds).append(default)
    }
}

impl ToDoc for ast::ConstGenericParam {
    fn to_doc<'a>(&self, ctx: &'a RewriteContext<'a>) -> Doc<'a> {
        let alloc = &ctx.alloc;

        let name = super::items::declared_name_doc(ctx, self.name(), self.name_hole());

        let ty = self
            .ty()
            .map_or_else(|| alloc.nil(), |ty| alloc.text(": ").append(ty.to_doc(ctx)));
        let default = if let Some(expr) = self.default_expr() {
            alloc.text(" = ").append(expr.to_doc(ctx))
        } else {
            alloc.nil()
        };

        alloc.text("const ").append(name).append(ty).append(default)
    }
}

/// A splice keeps its delimiters while its value uses ordinary expression
/// formatting. Token traversal also retains comments between `$`, `{`, and
/// the value, including line comments that require a following newline.
pub(super) fn quote_hole_doc<'a>(
    ctx: &'a RewriteContext<'a>,
    syntax: &parser::SyntaxNode,
) -> Doc<'a> {
    token_doc(
        ctx,
        syntax,
        ctx.config.indent_width as isize,
        |node| ast::Expr::cast(node).map(|expr| TokenPiece::new(expr.to_doc(ctx))),
        |_| None,
    )
}

impl ToDoc for ast::QuoteHole {
    fn to_doc<'a>(&self, ctx: &'a RewriteContext<'a>) -> Doc<'a> {
        quote_hole_doc(ctx, self.syntax())
    }
}

fn where_predicate_doc<'a>(
    predicate: ast::WhereClausePredicate,
    ctx: &'a RewriteContext<'a>,
) -> Doc<'a> {
    match predicate.kind() {
        ast::WherePredicateKind::Type(predicate) => predicate.to_doc(ctx),
        ast::WherePredicateKind::Hole(hole) => hole.to_doc(ctx),
        ast::WherePredicateKind::Const(predicate) => match predicate.expr() {
            Some(expr) => expr.to_doc(ctx),
            None => ctx.alloc.nil(),
        },
    }
}

/// Whether the clause ends with a braced condition and a `,`. That comma is
/// kept: without it, the parser reads a block that nothing continues as the
/// item's own block, so `fn f<T>() where T: Copy, { true },` in a trait
/// would become a function with a default body.
fn ends_with_braced_condition_and_comma(clause: &ast::WhereClause) -> bool {
    let Some(last) = clause.iter().last() else {
        return false;
    };
    let braced = match last.kind() {
        ast::WherePredicateKind::Const(predicate) => predicate
            .expr()
            .is_some_and(|expr| matches!(expr.kind(), ast::ExprKind::Block(_))),
        ast::WherePredicateKind::Type(_) | ast::WherePredicateKind::Hole(_) => false,
    };
    braced
        && std::iter::successors(last.syntax().next_sibling_or_token(), |element| {
            element.next_sibling_or_token()
        })
        .any(|element| element.kind() == SyntaxKind::Comma)
}

impl ToDoc for ast::WhereClause {
    fn to_doc<'a>(&self, ctx: &'a RewriteContext<'a>) -> Doc<'a> {
        let alloc = &ctx.alloc;

        let indent = ctx.config.clause_indent as isize;
        let trailing_comma = if ends_with_braced_condition_and_comma(self) {
            alloc.text(",")
        } else {
            alloc.nil()
        };

        if !has_comment_tokens(self.syntax()) {
            let predicates: Vec<_> = self
                .iter()
                .map(|predicate| where_predicate_doc(predicate, ctx))
                .collect();
            if predicates.is_empty() {
                return alloc.nil();
            }

            let sep = alloc.text(",").append(alloc.line());
            let inner = intersperse(alloc, predicates, sep)
                .append(trailing_comma)
                .group();

            return alloc
                .text("where")
                .append(alloc.line().append(inner).nest(indent))
                .group();
        }

        struct Entry<'a> {
            doc: Doc<'a>,
            blank_line_before: bool,
            is_predicate: bool,
        }

        let mut entries: Vec<Entry<'a>> = Vec::new();
        let mut pending_newlines = 0usize;

        for child in self.syntax().children_with_tokens() {
            match child {
                NodeOrToken::Node(node) => {
                    let Some(predicate) = ast::WhereClausePredicate::cast(node) else {
                        continue;
                    };
                    entries.push(Entry {
                        doc: where_predicate_doc(predicate, ctx),
                        blank_line_before: pending_newlines >= 2,
                        is_predicate: true,
                    });
                    pending_newlines = 0;
                }
                NodeOrToken::Token(token) => match token.kind() {
                    SyntaxKind::Newline => {
                        pending_newlines += newline_count(ctx.snippet(token.text_range()));
                    }
                    SyntaxKind::WhiteSpace | SyntaxKind::Comma | SyntaxKind::WhereKw => {}
                    SyntaxKind::Comment | SyntaxKind::DocComment => {
                        entries.push(Entry {
                            doc: alloc.text(ctx.snippet(token.text_range()).trim_end()),
                            blank_line_before: pending_newlines >= 2,
                            is_predicate: false,
                        });
                        pending_newlines = 0;
                    }
                    _ => {}
                },
            }
        }

        let last_predicate_idx = entries.iter().rposition(|e| e.is_predicate);
        if last_predicate_idx.is_none() {
            return alloc.nil();
        }

        let mut inner = alloc.nil();
        let mut is_first = true;

        for (idx, entry) in entries.into_iter().enumerate() {
            if is_first {
                is_first = false;
            } else {
                inner = inner.append(alloc.hardline());
                if entry.blank_line_before {
                    inner = inner.append(alloc.hardline());
                }
            }

            let doc = if !entry.is_predicate {
                entry.doc
            } else if last_predicate_idx != Some(idx) {
                entry.doc.append(alloc.text(","))
            } else {
                entry.doc.append(trailing_comma.clone())
            };
            inner = inner.append(doc);
        }

        alloc
            .text("where")
            .append(alloc.line().append(inner).nest(indent))
            .group()
    }
}

impl ToDoc for ast::WherePredicate {
    fn to_doc<'a>(&self, ctx: &'a RewriteContext<'a>) -> Doc<'a> {
        let alloc = &ctx.alloc;

        if !has_comment_tokens(self.syntax()) {
            let ty = match self.ty() {
                Some(t) => t.to_doc(ctx),
                None => return alloc.nil(),
            };

            if let Some(bounds) = self.bounds() {
                return ty.append(bounds.to_doc(ctx));
            }
            return ty;
        }

        let indent = ctx.config.clause_indent as isize;
        let mut doc = alloc.nil();
        let mut pending_newlines = 0usize;

        for child in self.syntax().children_with_tokens() {
            match child {
                NodeOrToken::Node(node) => {
                    let elem = if let Some(ty) = ast::Type::cast(node.clone()) {
                        ty.to_doc(ctx)
                    } else if let Some(bounds) = ast::TypeBoundList::cast(node) {
                        bounds.to_doc(ctx)
                    } else {
                        continue;
                    };

                    if pending_newlines > 0 {
                        doc = doc
                            .append(hardlines(alloc, pending_newlines).append(elem).nest(indent));
                        pending_newlines = 0;
                    } else {
                        doc = doc.append(elem);
                    }
                }
                NodeOrToken::Token(token) => match token.kind() {
                    SyntaxKind::Newline => {
                        pending_newlines += newline_count(ctx.snippet(token.text_range()));
                    }
                    SyntaxKind::WhiteSpace => {}
                    SyntaxKind::Comment | SyntaxKind::DocComment => {
                        let comment_text = alloc.text(ctx.snippet(token.text_range()).trim_end());

                        if pending_newlines > 0 {
                            doc = doc.append(
                                hardlines(alloc, pending_newlines)
                                    .append(comment_text)
                                    .nest(indent),
                            );
                            pending_newlines = 0;
                        } else {
                            doc = doc.append(alloc.text(" ")).append(comment_text);
                        }
                    }
                    _ => {}
                },
            }
        }

        doc
    }
}

impl ToDoc for ast::TypeBoundList {
    fn to_doc<'a>(&self, ctx: &'a RewriteContext<'a>) -> Doc<'a> {
        let alloc = &ctx.alloc;

        if self.into_iter().next().is_none() {
            return alloc.nil();
        }

        if has_comment_tokens(self.syntax()) {
            let indent = ctx.config.clause_indent as isize;
            return colon_plus_list_with_comments(ctx, self.syntax(), ast::TypeBound::cast, indent);
        }

        let bounds: Vec<_> = self.into_iter().map(|bound| bound.to_doc(ctx)).collect();
        alloc
            .text(": ")
            .append(intersperse(alloc, bounds, alloc.text(" + ")))
    }
}

impl ToDoc for ast::TypeBound {
    fn to_doc<'a>(&self, ctx: &'a RewriteContext<'a>) -> Doc<'a> {
        let alloc = &ctx.alloc;

        if let Some(trait_bound) = self.trait_bound() {
            match self.mode_token() {
                Some(mode) => alloc
                    .text(ctx.token(&mode))
                    .append(alloc.text(" "))
                    .append(trait_bound.to_doc(ctx)),
                None => trait_bound.to_doc(ctx),
            }
        } else if let Some(kind_bound) = self.kind_bound() {
            match named_kind_text(self.syntax()) {
                // A named kind keeps its parentheses, which
                // are part of it: `G: (Constraint)` is not `G: Constraint`.
                Some(text) => alloc.text(text),
                // Any other kind is formatted as it has always been.
                None => alloc.text(ctx.snippet_trimmed(&kind_bound)),
            }
        } else {
            alloc.nil()
        }
    }
}

/// Read the whole bound so the parentheses distinguishing a kind name
/// from a trait bound survive formatting.
fn named_kind_text(bound: &parser::SyntaxNode) -> Option<String> {
    let mut text = String::new();
    let mut has_name = false;
    for element in bound.descendants_with_tokens() {
        let NodeOrToken::Token(token) = element else {
            continue;
        };
        match token.kind() {
            SyntaxKind::Star => text.push('*'),
            SyntaxKind::LParen => text.push('('),
            SyntaxKind::RParen => text.push(')'),
            SyntaxKind::Arrow => text.push_str(" -> "),
            SyntaxKind::Ident => {
                has_name = true;
                text.push_str(token.text());
            }
            SyntaxKind::WhiteSpace | SyntaxKind::Newline => {}
            _ => return None,
        }
    }
    has_name.then_some(text)
}

impl ToDoc for ast::TraitRef {
    fn to_doc<'a>(&self, ctx: &'a RewriteContext<'a>) -> Doc<'a> {
        let alloc = &ctx.alloc;
        if let Some(shape) = self.fn_shape() {
            return shape.to_doc(ctx);
        }
        match self.path() {
            Some(p) => p.to_doc(ctx),
            None => alloc.nil(),
        }
    }
}

impl ToDoc for ast::FnShape {
    fn to_doc<'a>(&self, ctx: &'a RewriteContext<'a>) -> Doc<'a> {
        let alloc = &ctx.alloc;
        let indent = ctx.config.indent_width as isize;
        let params = self.params();
        let params_doc = |params: &ast::TupleType| {
            if has_comment_tokens(params.syntax()) {
                return block_list_with_comments(
                    ctx,
                    params.syntax(),
                    "(",
                    ")",
                    ast::Type::cast,
                    indent,
                    false,
                );
            }
            let args = params.elem_tys().map(|ty| ty.to_doc(ctx));
            alloc
                .text("(")
                .append(intersperse(alloc, args, alloc.text(", ")))
                .append(alloc.text(")"))
        };
        if !has_comment_tokens(self.syntax()) {
            let name = self
                .name()
                .map_or_else(|| alloc.nil(), |name| alloc.text(ctx.token(&name)));
            let params = params.as_ref().map_or_else(|| alloc.text("()"), params_doc);
            let ret = match self.ret_ty() {
                _ if self.infers_ret() => alloc.text(" -> _"),
                Some(ty) => alloc.text(" -> ").append(ty.to_doc(ctx)),
                None => alloc.nil(),
            };
            return name.append(params).append(ret);
        }
        token_doc(
            ctx,
            self.syntax(),
            indent,
            |node| {
                if let Some(params) = params.as_ref().filter(|params| *params.syntax() == node) {
                    return Some(TokenPiece::new(params_doc(params)));
                }
                ast::Type::cast(node).map(|ty| TokenPiece::new(ty.to_doc(ctx)))
            },
            |token| match token.kind() {
                SyntaxKind::Arrow => Some(TokenPiece::new(alloc.text("->")).spaces()),
                SyntaxKind::Ident | SyntaxKind::Underscore => {
                    Some(TokenPiece::new(alloc.text(ctx.token(&token))))
                }
                _ => None,
            },
        )
    }
}

impl ToDoc for ast::SuperTraitList {
    fn to_doc<'a>(&self, ctx: &'a RewriteContext<'a>) -> Doc<'a> {
        let alloc = &ctx.alloc;

        if self.into_iter().next().is_none() {
            return alloc.nil();
        }

        if !has_comment_tokens(self.syntax()) {
            let traits: Vec<_> = self.into_iter().map(|t| t.to_doc(ctx)).collect();
            let sep = alloc.text(" + ");
            return alloc.text(": ").append(intersperse(alloc, traits, sep));
        }

        let indent = ctx.config.clause_indent as isize;
        colon_plus_list_with_comments(ctx, self.syntax(), ast::TraitRef::cast, indent)
    }
}

impl ToDoc for ast::Type {
    fn to_doc<'a>(&self, ctx: &'a RewriteContext<'a>) -> Doc<'a> {
        match self.kind() {
            TypeKind::Mode(mode) => mode.to_doc(ctx),
            TypeKind::Ptr(ptr) => ptr.to_doc(ctx),
            TypeKind::Path(path) => path.to_doc(ctx),
            TypeKind::Call(call) => call.to_doc(ctx),
            TypeKind::Expr(expr) => expr.to_doc(ctx),
            TypeKind::TraitFamily(family) => family.to_doc(ctx),
            TypeKind::Tuple(tuple) => tuple.to_doc(ctx),
            TypeKind::Array(array) => array.to_doc(ctx),
            TypeKind::Never(never) => never.to_doc(ctx),
            TypeKind::QuoteHole(hole) => quote_hole_doc(ctx, hole.syntax()),
        }
    }
}

impl ToDoc for ast::CallType {
    fn to_doc<'a>(&self, ctx: &'a RewriteContext<'a>) -> Doc<'a> {
        let alloc = &ctx.alloc;
        let mut doc = match self.callee() {
            Some(callee) => callee.to_doc(ctx),
            None => alloc.nil(),
        };
        if let Some(args) = self.args() {
            doc = doc.append(args.to_doc(ctx));
        }
        if let Some(generic_args) = self.generic_args() {
            doc = doc.append(generic_args.to_doc(ctx));
        }
        doc
    }
}

impl ToDoc for ast::ExprType {
    fn to_doc<'a>(&self, ctx: &'a RewriteContext<'a>) -> Doc<'a> {
        match self.expr() {
            Some(expr) => expr.to_doc(ctx),
            None => ctx.alloc.nil(),
        }
    }
}

impl ToDoc for ast::TraitFamilyType {
    fn to_doc<'a>(&self, ctx: &'a RewriteContext<'a>) -> Doc<'a> {
        let alloc = &ctx.alloc;

        if has_comment_tokens(self.syntax()) {
            let indent = ctx.config.indent_width as isize;
            return token_doc(
                ctx,
                self.syntax(),
                indent,
                |node| {
                    ast::TraitRef::cast(node)
                        .map(|reference| TokenPiece::new(reference.to_doc(ctx)))
                },
                |token| match token.kind() {
                    SyntaxKind::TraitKw => {
                        Some(TokenPiece::new(alloc.text(ctx.token(&token))).space_after())
                    }
                    _ => None,
                },
            );
        }

        match self.trait_ref() {
            Some(reference) => alloc.text("trait ").append(reference.to_doc(ctx)),
            None => alloc.text("trait"),
        }
    }
}

impl ToDoc for ast::ModeType {
    fn to_doc<'a>(&self, ctx: &'a RewriteContext<'a>) -> Doc<'a> {
        let alloc = &ctx.alloc;

        if has_comment_tokens(self.syntax()) {
            let indent = ctx.config.indent_width as isize;
            return token_doc(
                ctx,
                self.syntax(),
                indent,
                |node| ast::Type::cast(node).map(|ty| TokenPiece::new(ty.to_doc(ctx))),
                |token| match token.kind() {
                    SyntaxKind::MutKw
                    | SyntaxKind::MaybeMutKw
                    | SyntaxKind::RefKw
                    | SyntaxKind::OwnKw => {
                        Some(TokenPiece::new(alloc.text(ctx.token(&token))).space_after())
                    }
                    _ => None,
                },
            );
        }

        let Some(mode) = self.mode_token() else {
            return self
                .inner()
                .map_or_else(|| alloc.nil(), |inner| inner.to_doc(ctx));
        };
        let mode = alloc.text(ctx.token(&mode));
        if let Some(inner) = self.inner() {
            mode.append(alloc.text(" ")).append(inner.to_doc(ctx))
        } else {
            mode
        }
    }
}

impl ToDoc for ast::PtrType {
    fn to_doc<'a>(&self, ctx: &'a RewriteContext<'a>) -> Doc<'a> {
        let alloc = &ctx.alloc;

        if !has_comment_tokens(self.syntax()) {
            let ptr = if self.star2().is_some() { "**" } else { "*" };
            return match self.inner() {
                Some(inner) => alloc.text(ptr).append(inner.to_doc(ctx)),
                None => alloc.text(ptr),
            };
        }

        let indent = ctx.config.indent_width as isize;
        token_doc(
            ctx,
            self.syntax(),
            indent,
            |node| ast::Type::cast(node).map(|ty| TokenPiece::new(ty.to_doc(ctx))),
            |token| match token.kind() {
                SyntaxKind::Star => Some(TokenPiece::new(alloc.text("*"))),
                SyntaxKind::Star2 => Some(TokenPiece::new(alloc.text("**"))),
                _ => None,
            },
        )
    }
}

impl ToDoc for ast::PathType {
    fn to_doc<'a>(&self, ctx: &'a RewriteContext<'a>) -> Doc<'a> {
        let alloc = &ctx.alloc;

        let mut doc = match self.path() {
            Some(p) => p.to_doc(ctx),
            None => return alloc.nil(),
        };

        if let Some(args) = self.generic_args() {
            doc = doc.append(args.to_doc(ctx));
        }

        doc
    }
}

impl ToDoc for ast::Path {
    fn to_doc<'a>(&self, ctx: &'a RewriteContext<'a>) -> Doc<'a> {
        let alloc = &ctx.alloc;

        if !has_comment_tokens(self.syntax()) {
            let segments: Vec<_> = self.segments().map(|seg| seg.to_doc(ctx)).collect();
            return intersperse(alloc, segments, alloc.text("::"));
        }

        let indent = ctx.config.indent_width as isize;
        token_doc(
            ctx,
            self.syntax(),
            indent,
            |node| ast::PathSegment::cast(node).map(|seg| TokenPiece::new(seg.to_doc(ctx))),
            |token| match token.kind() {
                SyntaxKind::Colon2 => Some(TokenPiece::new(alloc.text("::"))),
                _ => None,
            },
        )
    }
}

impl ToDoc for ast::PathSegment {
    fn to_doc<'a>(&self, ctx: &'a RewriteContext<'a>) -> Doc<'a> {
        let alloc = &ctx.alloc;

        if !has_comment_tokens(self.syntax()) {
            let mut doc = if let Some(hole) = self.name_hole() {
                hole.to_doc(ctx)
            } else if let Some(kind) = self.kind() {
                match kind {
                    ast::PathSegmentKind::QualifiedType(q) => q.to_doc(ctx),
                    ast::PathSegmentKind::Type(ty) => {
                        let has_parens = self
                            .syntax()
                            .children_with_tokens()
                            .any(|child| child.kind() == SyntaxKind::LParen);
                        if has_parens {
                            alloc
                                .text("(")
                                .append(ty.to_doc(ctx))
                                .append(alloc.text(")"))
                        } else {
                            ty.to_doc(ctx)
                        }
                    }
                    _ => self
                        .ident()
                        .map_or_else(|| alloc.nil(), |ident| alloc.text(ctx.token(&ident))),
                }
            } else {
                alloc.nil()
            };

            if let Some(args) = self.generic_args() {
                doc = doc.append(args.to_doc(ctx));
            }

            return doc;
        }

        let indent = ctx.config.indent_width as isize;
        token_doc(
            ctx,
            self.syntax(),
            indent,
            |node| {
                if let Some(hole) = ast::QuoteHole::cast(node.clone()) {
                    return Some(TokenPiece::new(hole.to_doc(ctx)));
                }
                if let Some(qualified) = ast::QualifiedType::cast(node.clone()) {
                    return Some(TokenPiece::new(qualified.to_doc(ctx)));
                }
                if let Some(ty) = ast::Type::cast(node.clone()) {
                    return Some(TokenPiece::new(ty.to_doc(ctx)));
                }
                ast::GenericArgList::cast(node).map(|args| TokenPiece::new(args.to_doc(ctx)))
            },
            |token| match token.kind() {
                SyntaxKind::Ident
                | SyntaxKind::SuperKw
                | SyntaxKind::SelfKw
                | SyntaxKind::SelfTypeKw
                | SyntaxKind::IngotKw
                | SyntaxKind::LParen
                | SyntaxKind::RParen => Some(TokenPiece::new(alloc.text(ctx.token(&token)))),
                _ => None,
            },
        )
    }
}

impl ToDoc for ast::QualifiedType {
    fn to_doc<'a>(&self, ctx: &'a RewriteContext<'a>) -> Doc<'a> {
        let alloc = &ctx.alloc;

        if !has_comment_tokens(self.syntax()) {
            let ty = match self.ty() {
                Some(t) => t.to_doc(ctx),
                None => return alloc.nil(),
            };
            let trait_path = match self.trait_qualifier() {
                Some(p) => p.to_doc(ctx),
                None => return alloc.nil(),
            };

            return alloc
                .text("<")
                .append(ty)
                .append(alloc.text(" as "))
                .append(trait_path)
                .append(alloc.text(">"));
        }

        let indent = ctx.config.indent_width as isize;
        token_doc(
            ctx,
            self.syntax(),
            indent,
            |node| {
                if let Some(ty) = ast::Type::cast(node.clone()) {
                    return Some(TokenPiece::new(ty.to_doc(ctx)));
                }
                ast::TraitRef::cast(node).map(|tr| TokenPiece::new(tr.to_doc(ctx)))
            },
            |token| match token.kind() {
                SyntaxKind::Lt => Some(TokenPiece::new(alloc.text("<"))),
                SyntaxKind::AsKw => Some(TokenPiece::new(alloc.text("as")).spaces()),
                SyntaxKind::Gt => Some(TokenPiece::new(alloc.text(">")).no_nest()),
                _ => None,
            },
        )
    }
}

impl ToDoc for ast::GenericArgList {
    fn to_doc<'a>(&self, ctx: &'a RewriteContext<'a>) -> Doc<'a> {
        let indent = ctx.config.indent_width as isize;
        // The parser reads `<<` as generic arguments only before a qualified
        // path such as `Wrapped<<T as Trait>::Item>`. Space out a bare
        // qualified first argument, `Wrapped< <T as Trait> >`, so it does not
        // become a left shift.
        let first_path = self
            .iter()
            .next()
            .and_then(|arg| match arg.kind() {
                GenericArgKind::Type(arg) => arg.ty(),
                _ => None,
            })
            .and_then(|ty| match ty.kind() {
                TypeKind::Path(ty) => ty.path(),
                _ => None,
            });
        let starts_with_bare_qualified_type = first_path.is_some_and(|path| {
            let mut segments = path.segments();
            segments
                .next()
                .is_some_and(|segment| segment.qualified_type().is_some())
                && segments.next().is_none()
        });
        if starts_with_bare_qualified_type {
            return block_list_spaced_auto(
                ctx,
                self.syntax(),
                "<",
                ">",
                ast::GenericArg::cast,
                indent,
                true,
            );
        }
        block_list_auto(
            ctx,
            self.syntax(),
            "<",
            ">",
            ast::GenericArg::cast,
            indent,
            true,
        )
    }
}

impl ToDoc for ast::GenericArg {
    fn to_doc<'a>(&self, ctx: &'a RewriteContext<'a>) -> Doc<'a> {
        match self.kind() {
            GenericArgKind::Type(ty_arg) => ty_arg.to_doc(ctx),
            GenericArgKind::Const(const_arg) => const_arg.to_doc(ctx),
            GenericArgKind::AssocType(assoc_arg) => assoc_arg.to_doc(ctx),
            GenericArgKind::Mode(mode) => ctx.alloc.text(if mode.is_mut() { "mut" } else { "ref" }),
            GenericArgKind::Infer(_) => ctx.alloc.text("_"),
            GenericArgKind::Kind(kind_arg) => ctx.alloc.text(ctx.snippet_trimmed(&kind_arg)),
        }
    }
}

impl ToDoc for ast::TypeGenericArg {
    fn to_doc<'a>(&self, ctx: &'a RewriteContext<'a>) -> Doc<'a> {
        match self.ty() {
            Some(t) => t.to_doc(ctx),
            None => ctx.alloc.nil(),
        }
    }
}

impl ToDoc for ast::ConstGenericArg {
    fn to_doc<'a>(&self, ctx: &'a RewriteContext<'a>) -> Doc<'a> {
        self.expr()
            .map_or_else(|| ctx.alloc.nil(), |e| e.to_doc(ctx))
    }
}

impl ToDoc for ast::AssocTypeGenericArg {
    fn to_doc<'a>(&self, ctx: &'a RewriteContext<'a>) -> Doc<'a> {
        let alloc = &ctx.alloc;

        let name = super::items::declared_name_doc(ctx, self.name(), self.name_hole());
        let Some(ty) = self.ty() else {
            return alloc.nil();
        };

        let args = self
            .generic_args()
            .map_or_else(|| alloc.nil(), |args| args.to_doc(ctx));
        name.append(args)
            .append(alloc.text(" = "))
            .append(ty.to_doc(ctx))
    }
}

impl ToDoc for ast::TupleType {
    fn to_doc<'a>(&self, ctx: &'a RewriteContext<'a>) -> Doc<'a> {
        if !has_comment_tokens(self.syntax()) {
            let mut elems = self.elem_tys();
            // A spread alone already makes a tuple.
            if let Some(elem) = elems.next()
                && elems.next().is_none()
                && !matches!(elem.kind(), ast::TypeKind::QuoteHole(hole) if hole.is_spread())
            {
                return singleton_tuple(ctx, "(", ")", elem.to_doc(ctx));
            }
        }

        let indent = ctx.config.indent_width as isize;
        block_list_auto(ctx, self.syntax(), "(", ")", ast::Type::cast, indent, true)
    }
}

impl ToDoc for ast::ArrayType {
    fn to_doc<'a>(&self, ctx: &'a RewriteContext<'a>) -> Doc<'a> {
        let alloc = &ctx.alloc;

        if !has_comment_tokens(self.syntax()) {
            let elem_ty = match self.elem_ty() {
                Some(t) => t.to_doc(ctx),
                None => return alloc.nil(),
            };
            let len = match self.len() {
                Some(l) => l.to_doc(ctx),
                None => return alloc.nil(),
            };

            return alloc
                .text("[")
                .append(elem_ty)
                .append(alloc.text("; "))
                .append(len)
                .append(alloc.text("]"));
        }

        let indent = ctx.config.indent_width as isize;
        token_doc(
            ctx,
            self.syntax(),
            indent,
            |node| {
                if let Some(ty) = ast::Type::cast(node.clone()) {
                    return Some(TokenPiece::new(ty.to_doc(ctx)));
                }
                ast::Expr::cast(node).map(|expr| TokenPiece::new(expr.to_doc(ctx)))
            },
            |token| match token.kind() {
                SyntaxKind::LBracket => Some(TokenPiece::new(alloc.text("["))),
                SyntaxKind::SemiColon => Some(TokenPiece::new(alloc.text(";")).space_after()),
                SyntaxKind::RBracket => Some(TokenPiece::new(alloc.text("]")).no_nest()),
                _ => None,
            },
        )
    }
}

impl ToDoc for ast::NeverType {
    fn to_doc<'a>(&self, ctx: &'a RewriteContext<'a>) -> Doc<'a> {
        ctx.alloc.text("!")
    }
}

// Forward declaration for expr::ToDoc - dispatches to specific expression types
impl ToDoc for ast::Expr {
    fn to_doc<'a>(&self, ctx: &'a RewriteContext<'a>) -> Doc<'a> {
        use parser::ast::ExprKind;
        match self.kind() {
            ExprKind::QuoteHole(hole) => quote_hole_doc(ctx, hole.syntax()),
            ExprKind::Quote(quote) => quote.to_doc(ctx),
            ExprKind::Lit(lit) => lit.to_doc(ctx),
            ExprKind::Block(block) => block.to_doc(ctx),
            ExprKind::Closure(closure) => closure.to_doc(ctx),
            ExprKind::Bin(bin) => bin.to_doc(ctx),
            ExprKind::Un(un) => un.to_doc(ctx),
            ExprKind::Cast(cast) => cast.to_doc(ctx),
            ExprKind::Try(try_) => try_.to_doc(ctx),
            ExprKind::Call(call) => call.to_doc(ctx),
            ExprKind::MacroCall(call) => call.to_doc(ctx),
            ExprKind::MethodCall(method) => method.to_doc(ctx),
            ExprKind::Path(path) => path.to_doc(ctx),
            ExprKind::RecordInit(record) => record.to_doc(ctx),
            ExprKind::Field(field) => field.to_doc(ctx),
            ExprKind::Index(index) => index.to_doc(ctx),
            ExprKind::Tuple(tuple) => tuple.to_doc(ctx),
            ExprKind::Array(array) => array.to_doc(ctx),
            ExprKind::ArrayRep(array_rep) => array_rep.to_doc(ctx),
            ExprKind::Let(let_expr) => let_expr.to_doc(ctx),
            ExprKind::If(if_expr) => if_expr.to_doc(ctx),
            ExprKind::Match(match_expr) => match_expr.to_doc(ctx),
            ExprKind::With(with_expr) => with_expr.to_doc(ctx),
            ExprKind::Unsafe(unsafe_expr) => unsafe_expr.to_doc(ctx),
            ExprKind::Paren(paren) => paren.to_doc(ctx),
            ExprKind::Assign(assign) => assign.to_doc(ctx),
            ExprKind::AugAssign(aug_assign) => aug_assign.to_doc(ctx),
        }
    }
}
