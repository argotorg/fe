//! Formatting for top-level items (functions, structs, enums, traits, etc.)

use pretty::DocAllocator;

use crate::RewriteContext;
use parser::{
    SyntaxKind,
    ast::{self, ImplItemKind, ItemKind, ItemModifierOwner, TraitItemKind, prelude::AstNode},
};

use super::types::{
    Doc, ToDoc, TokenPiece, block_list_auto, block_list_spaced_auto, block_list_with_comments,
    hardlines, has_comment_tokens, intersperse, newline_count, token_doc, token_doc_until_token,
    trailing_comment,
};

macro_rules! token_doc_item_like_if_comments {
    ($node:expr, $ctx:expr) => {
        if has_comment_tokens($node.syntax()) {
            return token_doc_item_like($ctx, $node.syntax());
        }
    };
}

fn token_piece_basic<'a>(
    ctx: &'a RewriteContext<'a>,
    token: parser::SyntaxToken,
) -> Option<TokenPiece<'a>> {
    use parser::syntax_kind::SyntaxKind::*;

    let alloc = &ctx.alloc;
    let text = alloc.text(token.text().to_string());
    Some(match token.kind() {
        FnKw => TokenPiece::new(alloc.nil()),
        // `pub(ingot)`: the restriction follows without a space.
        PubKw
            if token
                .next_sibling_or_token()
                .is_some_and(|next| next.kind() == LParen) =>
        {
            TokenPiece::new(text)
        }
        PubKw | UnsafeKw | MutKw | StructKw | ContractKw | EnumKw | TraitKw | MsgKw | ModKw
        | UseKw | ConstKw | StaticAssertKw | TypeKw | ExternKw => {
            TokenPiece::new(text).space_after()
        }
        ImplKw => TokenPiece::new(text),
        ForKw => TokenPiece::new(text).space_before(),
        // A module may itself be named `with`.
        Ident
            if token.text() == "with"
                && token.parent().is_some_and(|parent| {
                    matches!(parent.kind(), Impl | ImplTrait | WithProvider)
                        || ast::Mod::cast(parent)
                            .is_some_and(|module| module.name().as_ref() != Some(&token))
                }) =>
        {
            TokenPiece::new(text).spaces()
        }
        Eq | Arrow => TokenPiece::new(text).spaces(),
        _ => return None,
    })
}

fn token_doc_item_like<'a>(ctx: &'a RewriteContext<'a>, syntax: &parser::SyntaxNode) -> Doc<'a> {
    token_doc(
        ctx,
        syntax,
        0,
        |node| token_doc_item_node_piece(ctx, node),
        |token| token_piece_basic(ctx, token),
    )
}

fn token_doc_item_node_piece<'a>(
    ctx: &'a RewriteContext<'a>,
    node: parser::SyntaxNode,
) -> Option<TokenPiece<'a>> {
    macro_rules! piece {
        ($ty:ty) => {
            <$ty>::cast(node.clone()).map(|n| TokenPiece::new(n.to_doc(ctx)))
        };
        ($ty:ty, $m:ident) => {
            <$ty>::cast(node.clone()).map(|n| TokenPiece::new(n.to_doc(ctx)).$m())
        };
    }
    macro_rules! first_some {
        ($($expr:expr),+ $(,)?) => {
            None$(.or_else(|| $expr))+
        };
    }

    first_some!(
        piece!(ast::AttrList),
        // The `(` of a restriction is a token of the item; the node holds the
        // rest, such as `ingot)`.
        ast::VisRestriction::cast(node.clone()).map(|restriction| {
            TokenPiece::new(vis_restriction_body(&restriction, ctx).append(ctx.alloc.text(")")))
                .space_after()
        }),
        piece!(ast::FuncSignature),
        piece!(ast::QuoteHole),
        piece!(ast::FuncParamList),
        piece!(ast::GenericParamList),
        piece!(ast::TypeBoundList),
        piece!(ast::SuperTraitList),
        piece!(ast::WithProvider, space_before),
        piece!(ast::WhereClause, space_before),
        piece!(ast::UsesClause, space_before),
        ast::Path::cast(node.clone()).map(|path| {
            let piece = TokenPiece::new(path.to_doc(ctx));
            if node.parent().is_some_and(|parent| {
                matches!(parent.kind(), SyntaxKind::Mod | SyntaxKind::ImplTrait)
            }) {
                piece
            } else {
                piece.space_before()
            }
        }),
        piece!(ast::Pat),
        piece!(ast::TraitRef, space_before),
        piece!(ast::Type, space_before),
        // A block is an expression: it takes its own arm first, with its space.
        piece!(ast::BlockExpr, space_before),
        piece!(ast::Expr),
        piece!(ast::TupleType),
        piece!(ast::RecordFieldDefList, space_before),
        piece!(ast::VariantDefList, space_before),
        piece!(ast::TraitItemList, space_before),
        piece!(ast::ImplItemList, space_before),
        piece!(ast::ExternItemList, space_before),
        piece!(ast::RecvArmList, space_before),
        piece!(ast::MsgVariantList, space_before),
        piece!(ast::MsgVariantParams, space_before),
        ast::ItemList::cast(node.clone()).map(|items| {
            TokenPiece::new(block_items_doc(items.syntax(), ast::Item::cast, ctx)).space_before()
        }),
        piece!(ast::UseTree, space_before),
        piece!(ast::UsePath),
        piece!(ast::UsePathSegment),
        piece!(ast::UseTreeList),
        piece!(ast::UseAlias),
    )
}

pub(super) fn declared_name_doc<'a>(
    ctx: &'a RewriteContext<'a>,
    name: Option<parser::SyntaxToken>,
    hole: Option<ast::QuoteHole>,
) -> Doc<'a> {
    if let Some(hole) = hole {
        hole.to_doc(ctx)
    } else {
        name.map_or_else(|| ctx.alloc.nil(), |name| ctx.alloc.text(ctx.token(&name)))
    }
}

/// Helper to build attributes document for a node.
fn attrs_doc<'a, N: ast::AttrListOwner + AstNode>(
    node: &N,
    ctx: &'a RewriteContext<'a>,
) -> Doc<'a> {
    if let Some(attrs) = node.attr_list() {
        attrs.to_doc(ctx)
    } else {
        ctx.alloc.nil()
    }
}

/// The inside of a visibility restriction: `ingot` in `pub(ingot)`.
fn vis_restriction_body<'a>(
    restriction: &ast::VisRestriction,
    ctx: &'a RewriteContext<'a>,
) -> Doc<'a> {
    let alloc = &ctx.alloc;
    if restriction.ingot_kw().is_some() {
        alloc.text("ingot")
    } else if restriction.super_kw().is_some() {
        alloc.text("super")
    } else if restriction.in_kw().is_some() {
        let path = restriction
            .path()
            .map_or_else(|| alloc.nil(), |path| path.to_doc(ctx));
        alloc.text("in ").append(path)
    } else {
        alloc.nil()
    }
}

/// `pub `, `pub(ingot) `, or nothing.
fn visibility_doc<'a>(
    pub_kw: Option<parser::SyntaxToken>,
    restriction: Option<ast::VisRestriction>,
    ctx: &'a RewriteContext<'a>,
) -> Doc<'a> {
    let alloc = &ctx.alloc;
    if pub_kw.is_none() {
        return alloc.nil();
    }
    let restriction = restriction.map_or_else(
        || alloc.nil(),
        |restriction| {
            alloc
                .text("(")
                .append(vis_restriction_body(&restriction, ctx))
                .append(alloc.text(")"))
        },
    );
    alloc
        .text("pub")
        .append(restriction)
        .append(alloc.text(" "))
}

/// Helper to build item modifier document (pub, unsafe).
fn modifier_doc<'a, N: ItemModifierOwner + AstNode>(
    node: &N,
    ctx: &'a RewriteContext<'a>,
) -> Doc<'a> {
    let alloc = &ctx.alloc;
    let mut doc = visibility_doc(node.pub_kw(), node.vis_restriction(), ctx);
    if node.unsafe_kw().is_some() {
        doc = doc.append(alloc.text("unsafe "));
    }
    doc
}

/// Helper to build generics document.
fn generics_doc<'a, N: ast::GenericParamsOwner + AstNode>(
    node: &N,
    ctx: &'a RewriteContext<'a>,
) -> Doc<'a> {
    if let Some(generics) = node.generic_params() {
        generics.to_doc(ctx)
    } else {
        ctx.alloc.nil()
    }
}

/// Helper to build where clause document.
fn where_doc<'a, N: ast::WhereClauseOwner + AstNode>(
    node: &N,
    ctx: &'a RewriteContext<'a>,
) -> Doc<'a> {
    let alloc = &ctx.alloc;

    if let Some(where_clause) = node.where_clause() {
        if where_clause.iter().next().is_none() && !has_comment_tokens(where_clause.syntax()) {
            return alloc.nil();
        }

        let where_block = where_clause.to_doc(ctx);

        if ctx.config.where_new_line {
            alloc.hardline().append(where_block)
        } else {
            alloc.line().append(where_block).group()
        }
    } else {
        alloc.nil()
    }
}

/// Format a block of items `{ ... }`, preserving whether there was a blank line
/// between entries in the source (2+ newlines => one blank line; otherwise none).
/// Takes a syntax node and a function to cast child nodes to the item type.
fn block_items_doc<'a, T: ToDoc>(
    syntax: &parser::SyntaxNode,
    cast_fn: impl Fn(parser::SyntaxNode) -> Option<T>,
    ctx: &'a RewriteContext<'a>,
) -> Doc<'a> {
    use parser::syntax_kind::SyntaxKind;
    use parser::syntax_node::NodeOrToken;

    let alloc = &ctx.alloc;
    let mut inner = alloc.nil();
    let mut pending_newlines = 0usize;
    let mut is_first = true;
    let mut after_item = false;

    for child in syntax.children_with_tokens() {
        let entry_doc = match child {
            NodeOrToken::Node(node) => {
                // Modifier checkpoints can include leading trivia in the item.
                // Count its separator here, alongside trivia owned by the list.
                pending_newlines += node
                    .children_with_tokens()
                    .take_while(|child| {
                        matches!(child, NodeOrToken::Token(token) if matches!(token.kind(), SyntaxKind::Newline | SyntaxKind::WhiteSpace))
                    })
                    .filter_map(NodeOrToken::into_token)
                    .map(|token| newline_count(token.text()))
                    .sum::<usize>();
                after_item = node.kind() != SyntaxKind::AttrList;
                if node.kind() == SyntaxKind::AttrList {
                    // A module's inner attributes (`#![...]`), one per line,
                    // each kept exactly as written so string arguments keep
                    // their whitespace.
                    Some(intersperse(
                        alloc,
                        node.children()
                            .filter(|attr| attr.kind() == SyntaxKind::Attr)
                            .map(|attr| {
                                alloc.text(ctx.snippet(attr.text_range()).trim().to_string())
                            })
                            .collect::<Vec<_>>(),
                        alloc.hardline(),
                    ))
                } else {
                    cast_fn(node.clone())
                        .map(|item| item.to_doc(ctx))
                        .or_else(|| ast::QuoteHole::cast(node).map(|hole| hole.to_doc(ctx)))
                }
            }
            NodeOrToken::Token(token) => match token.kind() {
                SyntaxKind::Newline => {
                    pending_newlines += newline_count(ctx.snippet(token.text_range()));
                    None
                }
                SyntaxKind::WhiteSpace => None,
                SyntaxKind::Comment | SyntaxKind::DocComment => {
                    let comment = ctx.snippet(token.text_range()).trim_end();
                    let inline =
                        after_item && pending_newlines == 0 && token.kind() == SyntaxKind::Comment;
                    after_item = false;
                    if inline {
                        inner = inner.append(trailing_comment(alloc, comment));
                        None
                    } else {
                        Some(alloc.text(comment))
                    }
                }
                _ => None,
            },
        };

        let Some(entry_doc) = entry_doc else {
            continue;
        };

        if is_first {
            inner = inner.append(alloc.hardline());
            is_first = false;
        } else {
            // Preserve whether there was a blank line (2+ newlines) between entries.
            inner = inner.append(hardlines(alloc, pending_newlines));
        }

        pending_newlines = 0;
        inner = inner.append(entry_doc);
    }

    if is_first {
        return alloc.text("{}");
    }

    alloc
        .text("{")
        .append(inner.nest(ctx.config.indent_width as isize))
        .append(alloc.hardline())
        .append(alloc.text("}"))
}

impl ToDoc for ast::Root {
    fn to_doc<'a>(&self, ctx: &'a RewriteContext<'a>) -> Doc<'a> {
        use parser::syntax_kind::SyntaxKind;
        use parser::syntax_node::NodeOrToken;

        let alloc = &ctx.alloc;
        let mut result = alloc.nil();
        let mut pending_newlines = 0usize;
        let mut is_first = true;
        let mut after_item = false;

        for child in self.syntax().children_with_tokens() {
            match child {
                NodeOrToken::Node(node) => {
                    if !is_first {
                        // Collapse multiple blank lines to one
                        result = result.append(hardlines(alloc, pending_newlines));
                    }
                    pending_newlines = 0;
                    is_first = false;

                    if let Some(item_list) = ast::ItemList::cast(node.clone()) {
                        after_item = item_list
                            .syntax()
                            .last_child_or_token()
                            .and_then(NodeOrToken::into_node)
                            .is_some_and(|last| last.kind() != SyntaxKind::AttrList);
                        result = result.append(item_list.to_doc(ctx));
                    } else {
                        after_item = false;
                        result = result.append(alloc.text(ctx.snippet(node.text_range())));
                    }
                }
                NodeOrToken::Token(token) => {
                    match token.kind() {
                        SyntaxKind::Newline => {
                            pending_newlines = newline_count(ctx.snippet(token.text_range()));
                        }
                        SyntaxKind::WhiteSpace => {
                            // Skip stray whitespace between items/comments
                            continue;
                        }
                        _ => {
                            if after_item
                                && pending_newlines == 0
                                && token.kind() == SyntaxKind::Comment
                            {
                                after_item = false;
                                let comment = ctx.snippet(token.text_range()).trim_end();
                                result = result.append(trailing_comment(alloc, comment));
                                continue;
                            }
                            if !is_first {
                                // Collapse multiple blank lines to one
                                result = result.append(hardlines(alloc, pending_newlines));
                            }
                            after_item = false;
                            pending_newlines = 0;
                            is_first = false;

                            let text = ctx.snippet(token.text_range());
                            let text = if matches!(
                                token.kind(),
                                SyntaxKind::Comment | SyntaxKind::DocComment
                            ) {
                                text.trim_end()
                            } else {
                                text
                            };
                            result = result.append(alloc.text(text));
                        }
                    }
                }
            }
        }
        result
    }
}

impl ToDoc for ast::ItemList {
    fn to_doc<'a>(&self, ctx: &'a RewriteContext<'a>) -> Doc<'a> {
        use parser::syntax_kind::SyntaxKind;
        use parser::syntax_node::NodeOrToken;

        let alloc = &ctx.alloc;
        let mut result = alloc.nil();
        let mut pending_newlines = 0usize;
        let mut is_first = true;
        let mut after_item = false;

        for child in self.syntax().children_with_tokens() {
            match child {
                NodeOrToken::Node(node) => {
                    after_item = node.kind() != SyntaxKind::AttrList;
                    let doc = ast::Item::cast(node.clone())
                        .map(|item| item.to_doc(ctx))
                        .or_else(|| {
                            ast::QuoteHole::cast(node.clone()).map(|hole| hole.to_doc(ctx))
                        });
                    if let Some(doc) = doc {
                        // Add newlines that were accumulated from whitespace
                        if !is_first {
                            // Collapse multiple blank lines to one
                            result = result.append(hardlines(alloc, pending_newlines));
                        }
                        pending_newlines = 0;
                        is_first = false;
                        result = result.append(doc);
                    } else {
                        result = result.append(alloc.text(ctx.snippet(node.text_range())));
                    }
                }
                NodeOrToken::Token(token) => {
                    if token.kind() == SyntaxKind::Newline {
                        pending_newlines = newline_count(ctx.snippet(token.text_range()));
                    } else if token.kind() == SyntaxKind::Comment {
                        if after_item && pending_newlines == 0 {
                            after_item = false;
                            result = result.append(trailing_comment(alloc, ctx.token(&token)));
                            continue;
                        }
                        if !is_first {
                            // Collapse multiple blank lines to one
                            result = result.append(hardlines(alloc, pending_newlines));
                        }
                        after_item = false;
                        pending_newlines = 0;
                        is_first = false;
                        result = result.append(alloc.text(ctx.token(&token)));
                    } else {
                        // Skip other tokens
                    }
                }
            }
        }
        result
    }
}

impl ToDoc for ast::Item {
    fn to_doc<'a>(&self, ctx: &'a RewriteContext<'a>) -> Doc<'a> {
        match self.kind() {
            Some(ItemKind::Mod(mod_)) => mod_.to_doc(ctx),
            Some(ItemKind::Func(func)) => func.to_doc(ctx),
            Some(ItemKind::Struct(struct_)) => struct_.to_doc(ctx),
            Some(ItemKind::Contract(contract)) => contract.to_doc(ctx),
            Some(ItemKind::Enum(enum_)) => enum_.to_doc(ctx),
            Some(ItemKind::TypeAlias(type_alias)) => type_alias.to_doc(ctx),
            Some(ItemKind::Impl(impl_)) => impl_.to_doc(ctx),
            Some(ItemKind::Trait(trait_)) => trait_.to_doc(ctx),
            Some(ItemKind::ImplTrait(impl_trait)) => impl_trait.to_doc(ctx),
            Some(ItemKind::Const(const_)) => const_.to_doc(ctx),
            Some(ItemKind::StaticAssert(assert_)) => assert_.to_doc(ctx),
            Some(ItemKind::Use(use_)) => use_.to_doc(ctx),
            Some(ItemKind::Extern(extern_)) => extern_.to_doc(ctx),
            Some(ItemKind::Msg(msg)) => msg.to_doc(ctx),
            None => ctx.alloc.nil(),
        }
    }
}

impl ToDoc for ast::FuncSignature {
    fn to_doc<'a>(&self, ctx: &'a RewriteContext<'a>) -> Doc<'a> {
        func_sig_to_doc(self, ctx, false)
    }
}

/// Format a function signature.
/// If `include_body_sep` is true, includes a trailing separator that becomes
/// a space when flat and a newline when broken - used when the signature has
/// uses/where clauses so the opening brace moves to a new line with them.
fn func_sig_to_doc<'a>(
    sig: &ast::FuncSignature,
    ctx: &'a RewriteContext<'a>,
    include_body_sep: bool,
) -> Doc<'a> {
    use parser::syntax_kind::SyntaxKind;
    use parser::syntax_node::NodeOrToken;

    let alloc = &ctx.alloc;

    let name = declared_name_doc(ctx, sig.name(), sig.name_hole());

    let generics = generics_doc(sig, ctx);

    let params_doc = sig
        .params()
        .map_or_else(|| alloc.text("()"), |params| params.to_doc(ctx));

    let ret_doc = sig.ret_ty().map_or_else(
        || alloc.nil(),
        |ty| alloc.text(" -> ").append(ty.to_doc(ctx)),
    );

    let has_uses = sig.uses_clause().is_some();
    let has_where = sig.where_clause().is_some();
    // A bare `uses E` on its own line in a trait declares an associated row.
    // Keep only that ambiguous form attached to a trait declaration's signature.
    let keep_uses_inline = sig
        .syntax()
        .parent()
        .and_then(|func| func.parent())
        .and_then(|items| items.parent())
        .is_some_and(|parent| ast::Trait::can_cast(parent.kind()))
        && sig.uses_clause().is_some_and(|uses| {
            uses.syntax()
                .descendants_with_tokens()
                .filter_map(|element| element.into_token())
                .map(|token| token.kind())
                .filter(|kind| !kind.is_trivia() && *kind != SyntaxKind::Newline)
                .eq([SyntaxKind::UsesKw, SyntaxKind::Ident])
        });

    // Build the core signature (before uses/where) to measure its length
    let core_sig = alloc
        .text("fn ")
        .append(name.clone())
        .append(generics.clone())
        .append(params_doc.clone())
        .append(ret_doc.clone());

    // Measure the flat length of the core signature
    let core_flat_len = {
        let mut buf = Vec::new();
        let _ = core_sig.clone().into_doc().render(10000, &mut buf);
        let s = String::from_utf8(buf).unwrap_or_default();
        s.lines().next().map_or(0, |l| l.len())
    };

    // Force clauses to new lines if:
    // - uses_new_line/where_new_line config is set, OR
    // - the core signature is already long (> 60 chars)
    let force_uses_break =
        has_uses && !keep_uses_inline && (ctx.config.uses_new_line || core_flat_len > 60);
    let force_where_break = has_where && (ctx.config.where_new_line || core_flat_len > 60);
    let force_clause_break = force_uses_break || force_where_break;

    let uses_doc = sig.uses_clause().map_or_else(
        || alloc.nil(),
        |u| {
            if keep_uses_inline {
                alloc.text(" ").append(u.to_doc(ctx))
            } else if force_uses_break {
                alloc.hardline().append(u.to_doc(ctx))
            } else {
                alloc.line().append(u.to_doc(ctx))
            }
        },
    );

    let where_clause = if force_where_break {
        where_doc_forced(sig, ctx)
    } else {
        where_doc(sig, ctx)
    };

    // Body separator: space when flat, newline when broken
    let body_sep = if include_body_sep {
        if force_clause_break {
            alloc.hardline()
        } else {
            alloc.line()
        }
    } else {
        alloc.nil()
    };

    if !has_comment_tokens(sig.syntax()) {
        return alloc
            .text("fn ")
            .append(name)
            .append(generics)
            .append(params_doc)
            .append(ret_doc)
            .append(uses_doc)
            .append(where_clause)
            .append(body_sep)
            .max_width_group(ctx.config.fn_sig_width);
    }

    let indent = ctx.config.clause_indent as isize;
    let mut inner = name.clone();
    let mut pending_newlines = 0usize;
    let mut needs_space = false;

    for child in sig.syntax().children_with_tokens() {
        match child {
            NodeOrToken::Node(node) => {
                if let Some(uses) = ast::UsesClause::cast(node.clone()) {
                    if pending_newlines > 0 {
                        inner = inner
                            .append(hardlines(alloc, pending_newlines))
                            .append(uses.to_doc(ctx));
                        pending_newlines = 0;
                    } else {
                        inner = inner.append(uses_doc.clone());
                    }
                    needs_space = false;
                    continue;
                }
                if let Some(where_clause_node) = ast::WhereClause::cast(node.clone()) {
                    if pending_newlines > 0 {
                        inner = inner
                            .append(hardlines(alloc, pending_newlines))
                            .append(where_clause_node.to_doc(ctx));
                        pending_newlines = 0;
                    } else {
                        inner = inner.append(where_clause.clone());
                    }
                    needs_space = false;
                    continue;
                }

                let elem = if let Some(generics) = ast::GenericParamList::cast(node.clone()) {
                    generics.to_doc(ctx)
                } else if let Some(params) = ast::FuncParamList::cast(node.clone()) {
                    params.to_doc(ctx)
                } else if let Some(ty) = ast::Type::cast(node) {
                    ty.to_doc(ctx)
                } else {
                    continue;
                };

                if pending_newlines > 0 {
                    inner =
                        inner.append(hardlines(alloc, pending_newlines).append(elem).nest(indent));
                    pending_newlines = 0;
                } else {
                    if needs_space {
                        inner = inner.append(alloc.text(" "));
                    }
                    inner = inner.append(elem);
                }
                needs_space = false;
            }
            NodeOrToken::Token(token) => match token.kind() {
                SyntaxKind::Ident => {}
                SyntaxKind::Arrow => {
                    if pending_newlines > 0 {
                        inner = inner.append(
                            hardlines(alloc, pending_newlines)
                                .append(alloc.text("->"))
                                .nest(indent),
                        );
                        pending_newlines = 0;
                    } else {
                        inner = inner.append(alloc.text(" ->"));
                    }
                    needs_space = true;
                }
                SyntaxKind::Newline => {
                    pending_newlines += newline_count(ctx.snippet(token.text_range()));
                }
                SyntaxKind::WhiteSpace => {}
                SyntaxKind::Comment | SyntaxKind::DocComment => {
                    let comment = ctx.snippet(token.text_range()).trim_end();
                    let is_line_comment = comment.starts_with("//");
                    let comment_text = alloc.text(comment);

                    if pending_newlines > 0 {
                        inner = inner.append(
                            hardlines(alloc, pending_newlines)
                                .append(comment_text)
                                .nest(indent),
                        );
                        pending_newlines = 0;
                    } else {
                        inner = inner.append(alloc.text(" ")).append(comment_text);
                    }
                    needs_space = !is_line_comment;
                }
                _ => {}
            },
        }
    }

    alloc
        .text("fn ")
        .append(inner)
        .append(body_sep)
        .max_width_group(ctx.config.fn_sig_width)
}

/// Helper to build where clause document that is forced to a new line.
fn where_doc_forced<'a, N: ast::WhereClauseOwner + AstNode>(
    node: &N,
    ctx: &'a RewriteContext<'a>,
) -> Doc<'a> {
    let alloc = &ctx.alloc;

    if let Some(where_clause) = node.where_clause() {
        if where_clause.iter().next().is_none() && !has_comment_tokens(where_clause.syntax()) {
            return alloc.nil();
        }

        alloc.hardline().append(where_clause.to_doc(ctx))
    } else {
        alloc.nil()
    }
}

impl ToDoc for ast::Func {
    fn to_doc<'a>(&self, ctx: &'a RewriteContext<'a>) -> Doc<'a> {
        let alloc = &ctx.alloc;

        token_doc_item_like_if_comments!(self, ctx);

        let attrs = attrs_doc(self, ctx);
        let modifier = modifier_doc(self, ctx);
        let const_kw = if self.const_kw().is_some() {
            alloc.text("const ")
        } else {
            alloc.nil()
        };

        let doc = if let Some(body) = self.body() {
            let has_where = self.sig().where_clause().is_some();
            let has_uses = self.sig().uses_clause().is_some();

            if ctx.config.where_new_line {
                // Always put brace on new line
                let sig = self.sig().to_doc(ctx);
                sig.append(alloc.hardline()).append(body.to_doc(ctx))
            } else if has_where || has_uses {
                // Include body separator in the group so it breaks together with the signature
                let sig_with_body_sep = func_sig_to_doc(&self.sig(), ctx, true);
                sig_with_body_sep.append(body.to_doc(ctx))
            } else {
                // Simple case: space before brace
                let sig = self.sig().to_doc(ctx);
                sig.append(alloc.text(" ")).append(body.to_doc(ctx))
            }
        } else {
            self.sig().to_doc(ctx)
        };

        attrs.append(modifier).append(const_kw).append(doc)
    }
}

impl<T: ToDoc> ToDoc for ast::DeclListElement<T> {
    fn to_doc<'a>(&self, ctx: &'a RewriteContext<'a>) -> Doc<'a> {
        match self {
            Self::Element(item) => item.to_doc(ctx),
            Self::Spread(hole) => hole.to_doc(ctx),
        }
    }
}

impl ToDoc for ast::FuncParamList {
    fn to_doc<'a>(&self, ctx: &'a RewriteContext<'a>) -> Doc<'a> {
        let indent = ctx.config.indent_width as isize;
        let cast = ast::DeclListElement::<ast::FuncParam>::cast;
        if self.is_braced() {
            return block_list_spaced_auto(ctx, self.syntax(), "{", "}", cast, indent, true);
        }
        // No comma follows the `...` that ends a variadic function's
        // parameters.
        let variadic = self
            .elements()
            .last()
            .is_some_and(|element| {
                matches!(element, ast::DeclListElement::Element(param) if param.variadic_token().is_some())
            });
        block_list_auto(ctx, self.syntax(), "(", ")", cast, indent, !variadic)
    }
}

impl ToDoc for ast::FuncParam {
    fn to_doc<'a>(&self, ctx: &'a RewriteContext<'a>) -> Doc<'a> {
        let alloc = &ctx.alloc;

        if self.variadic_token().is_some() {
            return alloc.text("...");
        }

        if has_comment_tokens(self.syntax()) {
            return token_doc(
                ctx,
                self.syntax(),
                0,
                |node| {
                    if let Some(hole) = ast::QuoteHole::cast(node.clone()) {
                        return Some(TokenPiece::new(hole.to_doc(ctx)).space_before());
                    }
                    let doc = match ast::Type::cast(node.clone()) {
                        Some(ty) => ty.to_doc(ctx),
                        None => ast::Pat::cast(node)?.to_doc(ctx),
                    };
                    Some(TokenPiece::new(doc))
                },
                |token| {
                    let piece = TokenPiece::new(alloc.text(ctx.token(&token)));
                    match token.kind() {
                        SyntaxKind::Ident | SyntaxKind::SelfKw | SyntaxKind::Underscore => {
                            Some(piece.space_before())
                        }
                        SyntaxKind::MutKw
                        | SyntaxKind::MaybeMutKw
                        | SyntaxKind::VarKw
                        | SyntaxKind::RefKw
                        | SyntaxKind::OwnKw
                        | SyntaxKind::Colon => Some(piece.space_after()),
                        _ => None,
                    }
                },
            );
        }

        let mut doc = alloc.nil();

        if self.spread_token().is_some() {
            doc = doc.append(alloc.text(".."));
        }
        if self.mut_token().is_some() {
            doc = doc.append(alloc.text("mut "));
        }
        if self.maybe_mut_token().is_some() {
            doc = doc.append(alloc.text("mut? "));
        }
        if self.var_token().is_some() {
            doc = doc.append(alloc.text("var "));
        }
        if self.ref_token().is_some() {
            doc = doc.append(alloc.text("ref "));
        }
        if self.own_token().is_some() {
            doc = doc.append(alloc.text("own "));
        }

        let name = self.name();

        if self.is_label_suppressed() {
            doc = doc.append(alloc.text("_ "));
        }

        doc = doc.append(declared_name_doc(
            ctx,
            name.map(|name| name.syntax()),
            self.name_hole(),
        ));
        if let Some(pat) = self.pat() {
            doc = doc.append(pat.to_doc(ctx));
        }

        if let Some(ty) = self.ty() {
            if self.spread_token().is_none() {
                doc = doc.append(alloc.text(": "));
            }
            doc = doc.append(ty.to_doc(ctx));
        }

        doc
    }
}

impl ToDoc for ast::Struct {
    fn to_doc<'a>(&self, ctx: &'a RewriteContext<'a>) -> Doc<'a> {
        let alloc = &ctx.alloc;

        token_doc_item_like_if_comments!(self, ctx);

        let attrs = attrs_doc(self, ctx);
        let modifier = modifier_doc(self, ctx);

        let name = declared_name_doc(ctx, self.name(), self.name_hole());
        let generics = generics_doc(self, ctx);
        let where_clause = where_doc(self, ctx);

        if let Some(fields) = self.fields().filter(|f| f.is_tuple()) {
            return attrs
                .append(modifier)
                .append(alloc.text("struct "))
                .append(name)
                .append(generics)
                .append(fields.to_doc(ctx))
                .append(where_clause);
        }

        let fields_doc = self.fields().map_or_else(
            || alloc.text(" {}"),
            |f| alloc.text(" ").append(f.to_doc(ctx)),
        );

        attrs
            .append(modifier)
            .append(alloc.text("struct "))
            .append(name)
            .append(generics)
            .append(where_clause)
            .append(fields_doc)
    }
}

impl ToDoc for ast::RecordFieldDefList {
    fn to_doc<'a>(&self, ctx: &'a RewriteContext<'a>) -> Doc<'a> {
        let indent = ctx.config.indent_width as isize;
        if self.is_tuple() {
            return block_list_auto(
                ctx,
                self.syntax(),
                "(",
                ")",
                ast::RecordFieldDef::cast,
                indent,
                true,
            );
        }
        block_list_spaced_auto(
            ctx,
            self.syntax(),
            "{",
            "}",
            ast::DeclListElement::<ast::RecordFieldDef>::cast,
            indent,
            true,
        )
    }
}

impl ToDoc for ast::ContractFields {
    fn to_doc<'a>(&self, ctx: &'a RewriteContext<'a>) -> Doc<'a> {
        use parser::syntax_kind::SyntaxKind;
        use parser::syntax_node::NodeOrToken;

        let alloc = &ctx.alloc;
        let mut result = alloc.nil();
        let mut pending_newlines = 0usize;
        let mut is_first = true;
        let mut after_field = false;

        for child in self.syntax().children_with_tokens() {
            after_field |= child.as_node().is_some();
            let entry_doc = match child {
                NodeOrToken::Node(node) => ast::DeclListElement::<ast::RecordFieldDef>::cast(node)
                    .map(|field| field.to_doc(ctx).append(alloc.text(","))),
                NodeOrToken::Token(token) => match token.kind() {
                    SyntaxKind::Newline => {
                        pending_newlines += newline_count(ctx.snippet(token.text_range()));
                        None
                    }
                    SyntaxKind::WhiteSpace | SyntaxKind::Comma => None,
                    SyntaxKind::Comment | SyntaxKind::DocComment => {
                        let comment = ctx.snippet(token.text_range()).trim_end();
                        if after_field
                            && pending_newlines == 0
                            && token.kind() == SyntaxKind::Comment
                        {
                            after_field = false;
                            result = result.append(trailing_comment(alloc, comment));
                            None
                        } else {
                            Some(alloc.text(comment))
                        }
                    }
                    _ => None,
                },
            };

            let Some(entry_doc) = entry_doc else {
                continue;
            };

            if is_first {
                is_first = false;
            } else {
                // Preserve whether there was a blank line (2+ newlines) between entries.
                result = result.append(hardlines(alloc, pending_newlines));
            }

            pending_newlines = 0;
            result = result.append(entry_doc);
        }

        if is_first { alloc.nil() } else { result }
    }
}

impl ToDoc for ast::RecordFieldDef {
    fn to_doc<'a>(&self, ctx: &'a RewriteContext<'a>) -> Doc<'a> {
        let alloc = &ctx.alloc;

        token_doc_item_like_if_comments!(self, ctx);

        let attrs = attrs_doc(self, ctx);

        let mut doc = attrs;

        doc = doc.append(visibility_doc(self.pub_kw(), self.vis_restriction(), ctx));

        if self.unsafe_kw().is_some() {
            doc = doc.append(alloc.text("unsafe "));
        }

        if self.mut_kw().is_some() {
            doc = doc.append(alloc.text("mut "));
        }

        let name = self.name();
        let hole = self.name_hole();
        if name.is_none() && hole.is_none() {
            // A tuple struct field has no name.
            return self
                .ty()
                .map_or(doc.clone(), |ty| doc.append(ty.to_doc(ctx)));
        }
        doc = doc.append(declared_name_doc(ctx, name, hole));

        if let Some(ty) = self.ty() {
            doc = doc.append(alloc.text(": ")).append(ty.to_doc(ctx));
        }

        doc
    }
}

impl ToDoc for ast::Contract {
    fn to_doc<'a>(&self, ctx: &'a RewriteContext<'a>) -> Doc<'a> {
        use parser::syntax_kind::SyntaxKind;
        use parser::syntax_node::NodeOrToken;

        let alloc = &ctx.alloc;

        let uses_doc = self.uses_clause().map(|u| u.to_doc(ctx));

        let mut inner = alloc.nil();
        let mut pending_newlines = 0usize;
        let mut is_first = true;
        let mut in_body = false;
        let mut after_entry = false;

        for child in self.syntax().children_with_tokens() {
            match child {
                NodeOrToken::Token(token) if token.kind() == SyntaxKind::LBrace => {
                    in_body = true;
                    continue;
                }
                NodeOrToken::Token(token) if token.kind() == SyntaxKind::RBrace && in_body => {
                    break;
                }
                _ if !in_body => continue,
                NodeOrToken::Node(node) => {
                    let entry_doc = if let Some(fields) = ast::ContractFields::cast(node.clone()) {
                        (fields.syntax().children().any(|node| {
                            ast::DeclListElement::<ast::RecordFieldDef>::cast(node).is_some()
                        }) || has_comment_tokens(fields.syntax()))
                        .then(|| fields.to_doc(ctx))
                    } else if let Some(init) = ast::ContractInit::cast(node.clone()) {
                        Some(init.to_doc(ctx))
                    } else {
                        ast::ContractRecv::cast(node).map(|recv| recv.to_doc(ctx))
                    };

                    let Some(entry_doc) = entry_doc else {
                        continue;
                    };

                    if is_first {
                        inner = inner.append(alloc.hardline());
                        is_first = false;
                    } else {
                        inner = inner.append(hardlines(alloc, pending_newlines));
                    }

                    pending_newlines = 0;
                    after_entry = true;
                    inner = inner.append(entry_doc);
                }
                NodeOrToken::Token(token) => match token.kind() {
                    SyntaxKind::Newline => {
                        pending_newlines += newline_count(ctx.snippet(token.text_range()));
                    }
                    SyntaxKind::WhiteSpace => continue,
                    SyntaxKind::Comment | SyntaxKind::DocComment => {
                        let comment = ctx.snippet(token.text_range()).trim_end();

                        if after_entry
                            && pending_newlines == 0
                            && token.kind() == SyntaxKind::Comment
                        {
                            after_entry = false;
                            inner = inner.append(trailing_comment(alloc, comment));
                            continue;
                        }
                        after_entry = false;

                        if is_first {
                            inner = inner.append(alloc.hardline());
                            is_first = false;
                        } else {
                            inner = inner.append(hardlines(alloc, pending_newlines));
                        }

                        pending_newlines = 0;
                        inner = inner.append(alloc.text(comment));
                    }
                    _ => continue,
                },
            }
        }

        let body_doc = if is_first {
            alloc.text("{}")
        } else {
            alloc
                .text("{")
                .append(inner.nest(ctx.config.indent_width as isize))
                .append(alloc.hardline())
                .append(alloc.text("}"))
        };

        if !has_comment_tokens(self.syntax()) {
            let attrs = attrs_doc(self, ctx);
            let modifier = modifier_doc(self, ctx);

            let name = declared_name_doc(ctx, self.name(), self.name_hole());

            let uses_doc = uses_doc.map_or_else(|| alloc.nil(), |u| alloc.text(" ").append(u));

            return attrs
                .append(modifier)
                .append(alloc.text("contract "))
                .append(name)
                .append(uses_doc)
                .append(alloc.text(" "))
                .append(body_doc);
        }

        let (header_doc, ends_with_newline) = token_doc_until_token(
            ctx,
            self.syntax(),
            0,
            SyntaxKind::LBrace,
            |node| token_doc_item_node_piece(ctx, node),
            |token| token_piece_basic(ctx, token),
        );

        let sep = if ends_with_newline {
            alloc.nil()
        } else {
            alloc.text(" ")
        };

        header_doc.append(sep).append(body_doc)
    }
}

impl ToDoc for ast::ContractInit {
    fn to_doc<'a>(&self, ctx: &'a RewriteContext<'a>) -> Doc<'a> {
        let alloc = &ctx.alloc;

        token_doc_item_like_if_comments!(self, ctx);

        let attrs = attrs_doc(self, ctx);

        let params_doc = self
            .params()
            .map_or_else(|| alloc.text("()"), |params| params.to_doc(ctx));

        let uses_doc = self
            .uses_clause()
            .map_or_else(|| alloc.nil(), |u| alloc.line().append(u.to_doc(ctx)));

        let body_doc = self
            .body()
            .map_or_else(|| alloc.nil(), |b| alloc.line().append(b.to_doc(ctx)));

        attrs
            .append(alloc.text("init"))
            .append(params_doc)
            .append(uses_doc)
            .append(body_doc)
            .group()
    }
}

impl ToDoc for ast::ContractRecv {
    fn to_doc<'a>(&self, ctx: &'a RewriteContext<'a>) -> Doc<'a> {
        let alloc = &ctx.alloc;

        token_doc_item_like_if_comments!(self, ctx);

        let attrs = attrs_doc(self, ctx);

        let path_doc = self
            .path()
            .map_or_else(|| alloc.nil(), |p| alloc.text(" ").append(p.to_doc(ctx)));

        let arms_doc = self.arms().map_or_else(
            || alloc.text(" {}"),
            |arms| alloc.text(" ").append(arms.to_doc(ctx)),
        );

        attrs
            .append(alloc.text("recv"))
            .append(path_doc)
            .append(arms_doc)
    }
}

impl ToDoc for ast::RecvArmList {
    fn to_doc<'a>(&self, ctx: &'a RewriteContext<'a>) -> Doc<'a> {
        block_items_doc(
            self.syntax(),
            ast::DeclListElement::<ast::RecvArm>::cast,
            ctx,
        )
    }
}

impl ToDoc for ast::RecvArm {
    fn to_doc<'a>(&self, ctx: &'a RewriteContext<'a>) -> Doc<'a> {
        let alloc = &ctx.alloc;

        token_doc_item_like_if_comments!(self, ctx);

        let attrs = attrs_doc(self, ctx);

        let pat_doc = self.pat().map_or_else(|| alloc.nil(), |p| p.to_doc(ctx));

        let ret_ty_doc = self.ret_ty().map_or_else(
            || alloc.nil(),
            |ty| alloc.text(" -> ").append(ty.to_doc(ctx)),
        );

        let has_uses = self.uses_clause().is_some();

        // Measure the core signature (pattern + return type) to decide if uses should break
        let core_sig = pat_doc.clone().append(ret_ty_doc.clone());
        let core_flat_len = {
            let mut buf = Vec::new();
            let _ = core_sig.clone().into_doc().render(10000, &mut buf);
            let s = String::from_utf8(buf).unwrap_or_default();
            s.lines().next().map_or(0, |l| l.len())
        };

        // Force uses to a new line if:
        // - uses_new_line config is set, OR
        // - the core signature is long (> 40 chars)
        let force_uses_break = has_uses && (ctx.config.uses_new_line || core_flat_len > 40);

        let uses_doc = self.uses_clause().map_or_else(
            || alloc.nil(),
            |u| {
                if force_uses_break {
                    alloc.hardline().append(u.to_doc(ctx))
                } else {
                    alloc.text(" ").append(u.to_doc(ctx))
                }
            },
        );

        let body_doc = self.body().map_or_else(
            || alloc.nil(),
            |b| {
                if force_uses_break {
                    // If uses broke to new line, put body on new line too
                    alloc.hardline().append(b.to_doc(ctx))
                } else {
                    alloc.text(" ").append(b.to_doc(ctx))
                }
            },
        );

        attrs
            .append(pat_doc)
            .append(ret_ty_doc)
            .append(uses_doc)
            .append(body_doc)
    }
}

impl ToDoc for ast::Enum {
    fn to_doc<'a>(&self, ctx: &'a RewriteContext<'a>) -> Doc<'a> {
        let alloc = &ctx.alloc;

        token_doc_item_like_if_comments!(self, ctx);

        let attrs = attrs_doc(self, ctx);
        let modifier = modifier_doc(self, ctx);

        let name = declared_name_doc(ctx, self.name(), self.name_hole());
        let generics = generics_doc(self, ctx);
        let where_clause = where_doc(self, ctx);

        let variants_doc = self.variants().map_or_else(
            || alloc.text(" {}"),
            |v| alloc.text(" ").append(v.to_doc(ctx)),
        );

        attrs
            .append(modifier)
            .append(alloc.text("enum "))
            .append(name)
            .append(generics)
            .append(where_clause)
            .append(variants_doc)
    }
}

impl ToDoc for ast::VariantDefList {
    fn to_doc<'a>(&self, ctx: &'a RewriteContext<'a>) -> Doc<'a> {
        let indent = ctx.config.indent_width as isize;
        block_list_with_comments(
            ctx,
            self.syntax(),
            "{",
            "}",
            ast::DeclListElement::<ast::VariantDef>::cast,
            indent,
            true,
        )
    }
}

impl ToDoc for ast::VariantDef {
    fn to_doc<'a>(&self, ctx: &'a RewriteContext<'a>) -> Doc<'a> {
        let alloc = &ctx.alloc;

        token_doc_item_like_if_comments!(self, ctx);

        let attrs = attrs_doc(self, ctx);

        let name = declared_name_doc(ctx, self.name(), self.name_hole());

        let kind_doc = match self.kind() {
            ast::VariantKind::Unit => alloc.nil(),
            // A variant's one field takes no comma, unlike a one-element
            // tuple type.
            ast::VariantKind::Tuple(fields) => block_list_auto(
                ctx,
                fields.syntax(),
                "(",
                ")",
                ast::Type::cast,
                ctx.config.indent_width as isize,
                true,
            ),
            ast::VariantKind::Record(fields) => {
                if has_comment_tokens(fields.syntax()) {
                    return attrs.append(name.clone()).append(alloc.text(" ")).append(
                        fields
                            .to_doc(ctx)
                            .max_width_group(ctx.config.struct_variant_width),
                    );
                }

                // Format struct variant with max_width_group
                let field_docs: Vec<_> = fields.elements().map(|f| f.to_doc(ctx)).collect();

                if field_docs.is_empty() {
                    alloc.text(" {}")
                } else {
                    let indent = ctx.config.indent_width as isize;
                    let sep = alloc.text(",").append(alloc.line());
                    let inner = intersperse(alloc, field_docs, sep);
                    let trailing = alloc.text(",").flat_alt(alloc.nil());

                    // Use line() for spaced variant: renders as space when flat
                    let body = alloc
                        .text("{")
                        .append(alloc.line().append(inner).append(trailing).nest(indent))
                        .append(alloc.line())
                        .append(alloc.text("}"))
                        .max_width_group(ctx.config.struct_variant_width);

                    alloc.text(" ").append(body)
                }
            }
        };

        attrs.append(name).append(kind_doc)
    }
}

impl ToDoc for ast::Trait {
    fn to_doc<'a>(&self, ctx: &'a RewriteContext<'a>) -> Doc<'a> {
        let alloc = &ctx.alloc;

        token_doc_item_like_if_comments!(self, ctx);

        let attrs = attrs_doc(self, ctx);
        let modifier = modifier_doc(self, ctx);

        let name = declared_name_doc(ctx, self.name(), self.name_hole());
        let generics = generics_doc(self, ctx);

        let super_traits = self
            .super_trait_list()
            .map_or_else(|| alloc.nil(), |s| s.to_doc(ctx));

        let where_clause = where_doc(self, ctx);

        let items_doc = self.item_list().map_or_else(
            || alloc.text(" {}"),
            |items| alloc.text(" ").append(items.to_doc(ctx)),
        );

        attrs
            .append(modifier)
            .append(alloc.text("trait "))
            .append(name)
            .append(generics)
            .append(super_traits)
            .append(where_clause)
            .append(items_doc)
    }
}

impl ToDoc for ast::QuoteItemList {
    fn to_doc<'a>(&self, ctx: &'a RewriteContext<'a>) -> Doc<'a> {
        block_items_doc(
            self.syntax(),
            |node| {
                ast::TraitItem::cast(node.clone())
                    .map(QuoteItem::Member)
                    .or_else(|| ast::Item::cast(node).map(QuoteItem::Item))
            },
            ctx,
        )
    }
}

enum QuoteItem {
    Item(ast::Item),
    Member(ast::TraitItem),
}

impl ToDoc for QuoteItem {
    fn to_doc<'a>(&self, ctx: &'a RewriteContext<'a>) -> Doc<'a> {
        match self {
            Self::Item(item) => item.to_doc(ctx),
            Self::Member(member) => member.to_doc(ctx),
        }
    }
}

impl ToDoc for ast::TraitItemList {
    fn to_doc<'a>(&self, ctx: &'a RewriteContext<'a>) -> Doc<'a> {
        block_items_doc(self.syntax(), ast::TraitItem::cast, ctx)
    }
}

impl ToDoc for ast::TraitItem {
    fn to_doc<'a>(&self, ctx: &'a RewriteContext<'a>) -> Doc<'a> {
        match self.kind() {
            TraitItemKind::Func(func) => func.to_doc(ctx),
            TraitItemKind::Type(ty) => ty.to_doc(ctx),
            TraitItemKind::Const(c) => c.to_doc(ctx),
            TraitItemKind::Uses(row) => row.to_doc(ctx),
            TraitItemKind::Shape(shape) => shape.to_doc(ctx),
        }
    }
}

impl ToDoc for ast::TraitShapeItem {
    fn to_doc<'a>(&self, ctx: &'a RewriteContext<'a>) -> Doc<'a> {
        let alloc = &ctx.alloc;

        token_doc_item_like_if_comments!(self, ctx);

        let name = declared_name_doc(ctx, self.name(), self.name_hole());
        let ty_doc = self.ty().map_or_else(
            || alloc.nil(),
            |ty| alloc.text(" = ").append(ty.to_doc(ctx)),
        );

        attrs_doc(self, ctx)
            .append(alloc.text("shape "))
            .append(name)
            .append(ty_doc)
    }
}

impl ToDoc for ast::TraitUsesItem {
    fn to_doc<'a>(&self, ctx: &'a RewriteContext<'a>) -> Doc<'a> {
        let alloc = &ctx.alloc;

        token_doc_item_like_if_comments!(self, ctx);

        let name = declared_name_doc(ctx, self.name(), self.name_hole());
        let effects = if let Some(params) = self.param_list() {
            alloc.text(" = ").append(params.to_doc(ctx))
        } else if let Some(param) = self.param() {
            alloc.text(" = ").append(param.to_doc(ctx))
        } else {
            alloc.nil()
        };

        attrs_doc(self, ctx)
            .append(alloc.text("uses "))
            .append(name)
            .append(effects)
    }
}

impl ToDoc for ast::TraitTypeItem {
    fn to_doc<'a>(&self, ctx: &'a RewriteContext<'a>) -> Doc<'a> {
        let alloc = &ctx.alloc;

        token_doc_item_like_if_comments!(self, ctx);

        let attrs = attrs_doc(self, ctx);

        let name = declared_name_doc(ctx, self.name(), self.name_hole());

        let bounds_doc = self.bounds().map_or_else(|| alloc.nil(), |b| b.to_doc(ctx));

        let ty_doc = self.ty().map_or_else(
            || alloc.nil(),
            |ty| alloc.text(" = ").append(ty.to_doc(ctx)),
        );

        attrs
            .append(alloc.text("type "))
            .append(name)
            .append(bounds_doc)
            .append(ty_doc)
    }
}

impl ToDoc for ast::TraitConstItem {
    fn to_doc<'a>(&self, ctx: &'a RewriteContext<'a>) -> Doc<'a> {
        let alloc = &ctx.alloc;

        token_doc_item_like_if_comments!(self, ctx);

        let attrs = attrs_doc(self, ctx);

        let name = declared_name_doc(ctx, self.name(), self.name_hole());

        let ty_doc = self
            .ty()
            .map_or_else(|| alloc.nil(), |ty| alloc.text(": ").append(ty.to_doc(ctx)));

        let value_doc = self
            .value()
            .map_or_else(|| alloc.nil(), |v| alloc.text(" = ").append(v.to_doc(ctx)));

        let modifier = modifier_doc(self, ctx);

        attrs
            .append(modifier)
            .append(alloc.text("const "))
            .append(name)
            .append(ty_doc)
            .append(value_doc)
    }
}

impl ToDoc for ast::Impl {
    fn to_doc<'a>(&self, ctx: &'a RewriteContext<'a>) -> Doc<'a> {
        let alloc = &ctx.alloc;

        token_doc_item_like_if_comments!(self, ctx);

        let attrs = attrs_doc(self, ctx);
        let generics = generics_doc(self, ctx);

        let ty_doc = self
            .ty()
            .map_or_else(|| alloc.nil(), |ty| alloc.text(" ").append(ty.to_doc(ctx)));

        let where_clause = where_doc(self, ctx);

        let items_doc = self.item_list().map_or_else(
            || alloc.text(" {}"),
            |items| alloc.text(" ").append(items.to_doc(ctx)),
        );

        attrs
            .append(alloc.text("impl"))
            .append(generics)
            .append(ty_doc)
            .append(where_clause)
            .append(items_doc)
    }
}

impl ToDoc for ast::ImplItemList {
    fn to_doc<'a>(&self, ctx: &'a RewriteContext<'a>) -> Doc<'a> {
        block_items_doc(self.syntax(), ast::ImplItem::cast, ctx)
    }
}

impl ToDoc for ast::ImplItem {
    fn to_doc<'a>(&self, ctx: &'a RewriteContext<'a>) -> Doc<'a> {
        match self.kind() {
            ImplItemKind::Func(func) => func.to_doc(ctx),
            ImplItemKind::Const(c) => c.to_doc(ctx),
        }
    }
}

impl ToDoc for ast::WithProvider {
    fn to_doc<'a>(&self, ctx: &'a RewriteContext<'a>) -> Doc<'a> {
        if has_comment_tokens(self.syntax()) {
            return token_doc(
                ctx,
                self.syntax(),
                0,
                |node| ast::Type::cast(node).map(|ty| TokenPiece::new(ty.to_doc(ctx))),
                |token| token_piece_basic(ctx, token),
            );
        }
        let alloc = &ctx.alloc;
        alloc
            .text("with (")
            .append(
                self.provider()
                    .map_or_else(|| alloc.nil(), |ty| ty.to_doc(ctx)),
            )
            .append(alloc.text(")"))
    }
}

impl ToDoc for ast::ImplTrait {
    fn to_doc<'a>(&self, ctx: &'a RewriteContext<'a>) -> Doc<'a> {
        let alloc = &ctx.alloc;

        token_doc_item_like_if_comments!(self, ctx);

        let attrs = attrs_doc(self, ctx);
        let generics = generics_doc(self, ctx);

        let trait_doc = self
            .trait_ref()
            .map_or_else(|| alloc.nil(), |t| alloc.text(" ").append(t.to_doc(ctx)));

        let ty_doc = self.ty().map_or_else(
            || alloc.nil(),
            |ty| alloc.text(" for ").append(ty.to_doc(ctx)),
        );

        let where_clause = where_doc(self, ctx);

        let header = attrs
            .append(modifier_doc(self, ctx))
            .append(alloc.text("impl"))
            .append(generics)
            .append(trait_doc)
            .append(ty_doc);

        if let Some(provider) = self.derive_provider() {
            let provider_doc = alloc.text(" ").append(provider.to_doc(ctx));
            return header.append(where_clause).append(provider_doc);
        }

        let items_doc = self.item_list().map_or_else(
            || alloc.text(" {}"),
            |items| alloc.text(" ").append(items.to_doc(ctx)),
        );

        header.append(where_clause).append(items_doc)
    }
}

impl ToDoc for ast::Const {
    fn to_doc<'a>(&self, ctx: &'a RewriteContext<'a>) -> Doc<'a> {
        let alloc = &ctx.alloc;

        token_doc_item_like_if_comments!(self, ctx);

        let attrs = attrs_doc(self, ctx);
        let modifier = modifier_doc(self, ctx);

        let name = declared_name_doc(ctx, self.name(), self.name_hole());

        let ty_doc = self
            .ty()
            .map_or_else(|| alloc.nil(), |ty| alloc.text(": ").append(ty.to_doc(ctx)));

        let uses_doc = self
            .uses_clause()
            .map_or_else(|| alloc.nil(), |u| alloc.text(" ").append(u.to_doc(ctx)));

        let value_doc = self
            .value()
            .map_or_else(|| alloc.nil(), |v| alloc.text(" = ").append(v.to_doc(ctx)));

        attrs
            .append(modifier)
            .append(alloc.text("const "))
            .append(name)
            .append(ty_doc)
            .append(uses_doc)
            .append(value_doc)
    }
}

impl ToDoc for ast::StaticAssert {
    fn to_doc<'a>(&self, ctx: &'a RewriteContext<'a>) -> Doc<'a> {
        let alloc = &ctx.alloc;

        token_doc_item_like_if_comments!(self, ctx);

        let attrs = attrs_doc(self, ctx);
        let condition = self
            .condition()
            .map_or_else(|| alloc.nil(), |condition| condition.to_doc(ctx));

        attrs
            .append(alloc.text("static_assert("))
            .append(condition)
            .append(alloc.text(")"))
    }
}

impl ToDoc for ast::Use {
    fn to_doc<'a>(&self, ctx: &'a RewriteContext<'a>) -> Doc<'a> {
        let alloc = &ctx.alloc;

        token_doc_item_like_if_comments!(self, ctx);

        let attrs = attrs_doc(self, ctx);
        let modifier = modifier_doc(self, ctx);

        let tree_doc = self
            .use_tree()
            .map_or_else(|| alloc.nil(), |t| t.to_doc(ctx));

        attrs
            .append(modifier)
            .append(alloc.text("use "))
            .append(tree_doc)
    }
}

impl ToDoc for ast::UseTree {
    fn to_doc<'a>(&self, ctx: &'a RewriteContext<'a>) -> Doc<'a> {
        let alloc = &ctx.alloc;
        let mut doc = alloc.nil();

        token_doc_item_like_if_comments!(self, ctx);

        if let Some(path) = self.path() {
            doc = doc.append(path.to_doc(ctx));
        }

        if let Some(children) = self.children() {
            if self.path().is_some() {
                doc = doc.append(alloc.text("::"));
            }
            doc = doc.append(children.to_doc(ctx));
        }

        if let Some(alias) = self.alias() {
            doc = doc.append(alias.to_doc(ctx));
        }

        doc
    }
}

impl ToDoc for ast::UseTreeList {
    fn to_doc<'a>(&self, ctx: &'a RewriteContext<'a>) -> Doc<'a> {
        let indent = ctx.config.indent_width as isize;
        block_list_auto(
            ctx,
            self.syntax(),
            "{",
            "}",
            ast::UseTree::cast,
            indent,
            true,
        )
        .max_width_group(ctx.config.use_tree_width)
    }
}

impl ToDoc for ast::UsePath {
    fn to_doc<'a>(&self, ctx: &'a RewriteContext<'a>) -> Doc<'a> {
        let alloc = &ctx.alloc;

        token_doc_item_like_if_comments!(self, ctx);

        let segments: Vec<_> = self.into_iter().map(|seg| seg.to_doc(ctx)).collect();

        let sep = alloc.text("::");
        intersperse(alloc, segments, sep)
    }
}

impl ToDoc for ast::UsePathSegment {
    fn to_doc<'a>(&self, ctx: &'a RewriteContext<'a>) -> Doc<'a> {
        let alloc = &ctx.alloc;

        if let Some(hole) = self.name_hole() {
            return hole.to_doc(ctx);
        }

        use parser::ast::UsePathSegmentKind::*;
        match self.kind() {
            Some(Ingot(token) | Super(token) | Self_(token) | Ident(token) | Glob(token)) => {
                alloc.text(ctx.token(&token))
            }
            None => alloc.nil(),
        }
    }
}

impl ToDoc for ast::UseAlias {
    fn to_doc<'a>(&self, ctx: &'a RewriteContext<'a>) -> Doc<'a> {
        let alloc = &ctx.alloc;

        let alias = self.alias();
        let hole = self.name_hole();
        if alias.is_some() || hole.is_some() {
            alloc
                .text(" as ")
                .append(declared_name_doc(ctx, alias, hole))
        } else {
            alloc.nil()
        }
    }
}

impl ToDoc for ast::TypeAlias {
    fn to_doc<'a>(&self, ctx: &'a RewriteContext<'a>) -> Doc<'a> {
        let alloc = &ctx.alloc;

        token_doc_item_like_if_comments!(self, ctx);

        let attrs = attrs_doc(self, ctx);
        let modifier = modifier_doc(self, ctx);

        let alias = declared_name_doc(ctx, self.alias(), self.name_hole());
        let generics = generics_doc(self, ctx);

        let ty_doc = self.ty().map_or_else(
            || alloc.nil(),
            |ty| alloc.text(" = ").append(ty.to_doc(ctx)),
        );

        attrs
            .append(modifier)
            .append(alloc.text("type "))
            .append(alias)
            .append(generics)
            .append(ty_doc)
    }
}

impl ToDoc for ast::Mod {
    fn to_doc<'a>(&self, ctx: &'a RewriteContext<'a>) -> Doc<'a> {
        let alloc = &ctx.alloc;

        token_doc_item_like_if_comments!(self, ctx);

        let attrs = attrs_doc(self, ctx);
        let modifier = modifier_doc(self, ctx);

        let name = declared_name_doc(ctx, self.name(), self.name_hole());

        let header = attrs
            .append(modifier)
            .append(alloc.text("mod "))
            .append(name);

        let provider_doc = self
            .generate_provider()
            .map_or_else(|| alloc.nil(), |wp| alloc.text(" ").append(wp.to_doc(ctx)));

        let expr_doc = self.generate_expr().map_or_else(
            || alloc.nil(),
            |expr| alloc.text(" = ").append(expr.to_doc(ctx)),
        );

        let items_doc = self.items().map_or_else(
            || alloc.nil(),
            |items| {
                alloc
                    .text(" ")
                    .append(block_items_doc(items.syntax(), ast::Item::cast, ctx))
            },
        );

        header
            .append(provider_doc)
            .append(expr_doc)
            .append(items_doc)
    }
}

impl ToDoc for ast::Extern {
    fn to_doc<'a>(&self, ctx: &'a RewriteContext<'a>) -> Doc<'a> {
        let alloc = &ctx.alloc;

        token_doc_item_like_if_comments!(self, ctx);

        let attrs = attrs_doc(self, ctx);

        let items_doc = self.extern_block().map_or_else(
            || alloc.text(" {}"),
            |items| alloc.text(" ").append(items.to_doc(ctx)),
        );

        attrs.append(alloc.text("extern")).append(items_doc)
    }
}

impl ToDoc for ast::ExternItemList {
    fn to_doc<'a>(&self, ctx: &'a RewriteContext<'a>) -> Doc<'a> {
        block_items_doc(self.syntax(), ast::Func::cast, ctx)
    }
}

impl ToDoc for ast::Msg {
    fn to_doc<'a>(&self, ctx: &'a RewriteContext<'a>) -> Doc<'a> {
        let alloc = &ctx.alloc;

        token_doc_item_like_if_comments!(self, ctx);

        let attrs = attrs_doc(self, ctx);
        let modifier = modifier_doc(self, ctx);

        let name = declared_name_doc(ctx, self.name(), self.name_hole());

        let variants_doc = self.variants().map_or_else(
            || alloc.text(" {}"),
            |v| alloc.text(" ").append(v.to_doc(ctx)),
        );

        attrs
            .append(modifier)
            .append(alloc.text("msg "))
            .append(name)
            .append(variants_doc)
    }
}

impl ToDoc for ast::MsgVariantList {
    fn to_doc<'a>(&self, ctx: &'a RewriteContext<'a>) -> Doc<'a> {
        let indent = ctx.config.indent_width as isize;
        block_list_with_comments(
            ctx,
            self.syntax(),
            "{",
            "}",
            ast::DeclListElement::<ast::MsgVariant>::cast,
            indent,
            true,
        )
    }
}

impl ToDoc for ast::MsgVariant {
    fn to_doc<'a>(&self, ctx: &'a RewriteContext<'a>) -> Doc<'a> {
        let alloc = &ctx.alloc;

        token_doc_item_like_if_comments!(self, ctx);

        let attrs = attrs_doc(self, ctx);

        let name = declared_name_doc(ctx, self.name(), self.name_hole());

        let params_doc = self
            .params()
            .map_or_else(|| alloc.nil(), |p| alloc.text(" ").append(p.to_doc(ctx)));

        let ret_ty_doc = self.ret_ty().map_or_else(
            || alloc.nil(),
            |ty| alloc.text(" -> ").append(ty.to_doc(ctx)),
        );

        attrs.append(name).append(params_doc).append(ret_ty_doc)
    }
}

impl ToDoc for ast::MsgVariantParams {
    fn to_doc<'a>(&self, ctx: &'a RewriteContext<'a>) -> Doc<'a> {
        let indent = ctx.config.indent_width as isize;
        block_list_spaced_auto(
            ctx,
            self.syntax(),
            "{",
            "}",
            ast::DeclListElement::<ast::RecordFieldDef>::cast,
            indent,
            true,
        )
    }
}
