use std::convert::Infallible;
use unwrap_infallible::UnwrapInfallible;

use super::path::PathScope;
use super::{
    Checkpoint, ErrProof, Parser, Recovery, define_scope, parse_list, token_stream::TokenStream,
};
use crate::{ExpectedKind, SyntaxKind};

/// Parses the attributes and doc comments that start at the current token.
///
/// Every `#` starts an attribute here, including one that is not followed by
/// `[`, which [`AttrScope`] reports. Scopes such as `ItemListScope` stop error
/// recovery at `#` because an attribute can start an element, so a `#` that
/// this function left alone would never be consumed.
pub(super) fn parse_attr_list<S: TokenStream>(
    parser: &mut Parser<S>,
) -> Result<Option<Checkpoint>, Recovery<ErrProof>> {
    if matches!(
        parser.current_kind(),
        Some(SyntaxKind::Pound | SyntaxKind::DocComment)
    ) {
        parser.parse_cp(AttrListScope::default(), None).map(Some)
    } else {
        Ok(None)
    }
}

pub(super) fn parse_inner_attr_list<S: TokenStream>(
    parser: &mut Parser<S>,
) -> Result<Option<Checkpoint>, Recovery<ErrProof>> {
    if matches!(
        parser.peek_n_non_trivia(3).as_slice(),
        [SyntaxKind::Pound, SyntaxKind::Not, SyntaxKind::LBracket]
    ) {
        parser
            .parse_cp(InnerAttrListScope::default(), None)
            .map(Some)
    } else {
        Ok(None)
    }
}

define_scope! { pub(crate) AttrListScope, AttrList, (Newline) }
impl super::Parse for AttrListScope {
    type Error = Recovery<ErrProof>;

    fn parse<S: TokenStream>(&mut self, parser: &mut Parser<S>) -> Result<(), Self::Error> {
        loop {
            parser.set_newline_as_trivia(true);
            match parser.current_kind() {
                Some(SyntaxKind::Pound) => {
                    parser.parse(AttrScope::default())?;
                }
                Some(SyntaxKind::DocComment) => parser
                    .parse(DocCommentAttrScope::default())
                    .unwrap_infallible(),
                _ => break,
            };
            parser.set_newline_as_trivia(false);
            if parser.find(
                SyntaxKind::Newline,
                ExpectedKind::Separator {
                    separator: SyntaxKind::Newline,
                    element: SyntaxKind::Attr,
                },
            )? {
                parser.bump();
            }
        }
        Ok(())
    }
}

define_scope! { pub(crate) InnerAttrListScope, AttrList, (Newline) }
impl super::Parse for InnerAttrListScope {
    type Error = Recovery<ErrProof>;

    fn parse<S: TokenStream>(&mut self, parser: &mut Parser<S>) -> Result<(), Self::Error> {
        loop {
            parser.set_newline_as_trivia(true);
            if !matches!(
                parser.peek_n_non_trivia(3).as_slice(),
                [SyntaxKind::Pound, SyntaxKind::Not, SyntaxKind::LBracket]
            ) {
                break;
            }
            parser.parse(InnerAttrScope::default())?;
            parser.set_newline_as_trivia(false);
            if parser.current_kind().is_none() {
                break;
            }
            if parser.find(
                SyntaxKind::Newline,
                ExpectedKind::Separator {
                    separator: SyntaxKind::Newline,
                    element: SyntaxKind::Attr,
                },
            )? {
                parser.bump();
            }
        }
        Ok(())
    }
}

define_scope! { AttrScope, Attr, (RBracket) }
impl super::Parse for AttrScope {
    type Error = Recovery<ErrProof>;

    fn parse<S: TokenStream>(&mut self, parser: &mut Parser<S>) -> Result<(), Self::Error> {
        parser.set_newline_as_trivia(false);
        parser.bump_expected(SyntaxKind::Pound);

        // Expect the opening bracket for a Rust-style outer attribute: #[ ... ]
        parser.bump_or_recover(SyntaxKind::LBracket, "expected `[` after `#`")?;

        // `unsafe(..)` wraps an attribute whose correctness the compiler can't
        // check: `#[unsafe(export)]`.
        let is_unsafe = parser.bump_if(SyntaxKind::UnsafeKw);
        if is_unsafe {
            parser.bump_or_recover(SyntaxKind::LParen, "expected `(` after `unsafe`")?;
        }

        // Parse the attribute path (e.g., foo, foo::bar). Recover on failure.
        parser.parse_or_recover(PathScope::default())?;

        // After the path, support either a meta list `(...)` or a name-value `= <expr>`.
        match parser.current_kind() {
            Some(SyntaxKind::LParen) => {
                parser.parse(AttrArgListScope::default())?;
            }
            Some(SyntaxKind::Eq) => {
                // Bump '=' then parse an expression value (e.g. `#[selector = sol("...")]`).
                parser.bump();
                parser.parse(AttrValueExprScope::default())?;
            }
            _ => {}
        }

        if is_unsafe {
            parser.bump_or_recover(SyntaxKind::RParen, "expected `)` to close `unsafe(`")?;
        }

        // Expect the closing bracket of the attribute.
        parser.bump_or_recover(SyntaxKind::RBracket, "expected `]` to close attribute")?;
        Ok(())
    }
}

define_scope! { InnerAttrScope, Attr, (RBracket) }
impl super::Parse for InnerAttrScope {
    type Error = Recovery<ErrProof>;

    fn parse<S: TokenStream>(&mut self, parser: &mut Parser<S>) -> Result<(), Self::Error> {
        parser.set_newline_as_trivia(false);
        parser.bump_expected(SyntaxKind::Pound);
        parser.bump_or_recover(SyntaxKind::Not, "expected `!` after `#` in inner attribute")?;
        parser.bump_or_recover(SyntaxKind::LBracket, "expected `[` after `#!`")?;

        if parser.is_ident("default_bounds")
            && parser.peek_n_non_trivia(2).get(1) != Some(&SyntaxKind::Colon2)
        {
            parser.parse(DefaultBoundsPathScope::default())?;
            if parser.current_kind() != Some(SyntaxKind::LParen) {
                let proof = parser
                    .error_msg_on_current_token("expected a parenthesized list of default bounds");
                parser.try_recover().map_err(|r| r.add_err_proof(proof))?;
            } else {
                parser.parse(DefaultBoundsListScope::default())?;
            }
            return parser.bump_or_recover(SyntaxKind::RBracket, "expected `]` to close attribute");
        }

        parser.parse_or_recover(PathScope::default())?;

        match parser.current_kind() {
            Some(SyntaxKind::LParen) => {
                parser.parse(AttrArgListScope::default())?;
            }
            Some(SyntaxKind::Eq) => {
                parser.bump();
                parser.parse(AttrValueExprScope::default())?;
            }
            _ => {}
        }

        parser.bump_or_recover(SyntaxKind::RBracket, "expected `]` to close attribute")?;
        Ok(())
    }
}

// Reuse the attribute list and path node shapes while requiring plain paths,
// rather than accepting expressions or key-value pairs as a normal attribute
// would. The compiler validates which paths and source locations are allowed.
define_scope! { DefaultBoundsListScope, AttrArgList, (Comma, RParen) }
impl super::Parse for DefaultBoundsListScope {
    type Error = Recovery<ErrProof>;

    fn parse<S: TokenStream>(&mut self, parser: &mut Parser<S>) -> Result<(), Self::Error> {
        parser.set_newline_as_trivia(true);
        parse_list(
            parser,
            false,
            SyntaxKind::AttrArgList,
            (SyntaxKind::LParen, SyntaxKind::RParen),
            |parser| parser.parse(DefaultBoundArgScope::default()),
        )
    }
}

define_scope! { DefaultBoundArgScope, AttrArg }
impl super::Parse for DefaultBoundArgScope {
    type Error = Recovery<ErrProof>;

    fn parse<S: TokenStream>(&mut self, parser: &mut Parser<S>) -> Result<(), Self::Error> {
        parser.parse(DefaultBoundsPathScope::default())?;
        if !matches!(
            parser.current_kind(),
            Some(SyntaxKind::Comma | SyntaxKind::RParen)
        ) {
            let proof =
                parser.error_msg_on_current_token("expected `,` or `)` after a default bound path");
            // Consume the whole invalid value so a splice cannot close the surrounding quote.
            if parser.bump_if(SyntaxKind::Eq) {
                return parser.parse(AttrArgValueScope::default());
            }
            parser.try_recover().map_err(|r| r.add_err_proof(proof))?;
        }
        Ok(())
    }
}

define_scope! { DefaultBoundsPathScope, Path }
impl super::Parse for DefaultBoundsPathScope {
    type Error = Recovery<ErrProof>;

    fn parse<S: TokenStream>(&mut self, parser: &mut Parser<S>) -> Result<(), Self::Error> {
        parser.parse(DefaultBoundsPathSegmentScope::new(true))?;
        while parser.bump_if(SyntaxKind::Colon2) {
            parser.parse(DefaultBoundsPathSegmentScope::new(false))?;
        }
        Ok(())
    }
}

define_scope! { DefaultBoundsPathSegmentScope { root: bool }, PathSegment }
impl super::Parse for DefaultBoundsPathSegmentScope {
    type Error = Recovery<ErrProof>;

    fn parse<S: TokenStream>(&mut self, parser: &mut Parser<S>) -> Result<(), Self::Error> {
        if parser.bump_if(SyntaxKind::Ident) || (self.root && parser.bump_if(SyntaxKind::IngotKw)) {
            return Ok(());
        }
        let proof =
            parser.error_msg_on_current_token("expected an identifier in a default bound path");
        if parser.parse_name_hole()? {
            return Ok(());
        }
        parser.try_recover().map_err(|r| r.add_err_proof(proof))
    }
}

define_scope! { AttrArgListScope, AttrArgList, (Comma, RParen) }
impl super::Parse for AttrArgListScope {
    type Error = Recovery<ErrProof>;

    fn parse<S: TokenStream>(&mut self, parser: &mut Parser<S>) -> Result<(), Self::Error> {
        parse_list(
            parser,
            false,
            SyntaxKind::AttrArgList,
            (SyntaxKind::LParen, SyntaxKind::RParen),
            |parser| parser.parse(AttrArgScope::default()),
        )
    }
}

define_scope! { AttrArgScope, AttrArg }
impl super::Parse for AttrArgScope {
    type Error = Recovery<ErrProof>;

    fn parse<S: TokenStream>(&mut self, parser: &mut Parser<S>) -> Result<(), Self::Error> {
        // An argument that is not `key` or `key = value` is an expression, as
        // in `#[slot(BASE + 1)]`.
        if !starts_attr_arg_key(parser) {
            return parser.parse(AttrValueExprScope::default());
        }

        // Parse the key as a path
        parser.set_scope_recovery_stack(&[SyntaxKind::Ident, SyntaxKind::Eq]);

        // TODO: this should be a "SimplePath" that doesn't allow generic args
        parser.parse_or_recover(PathScope::default())?;
        // Optional `= value`
        if parser.current_kind() == Some(SyntaxKind::Eq) {
            parser.bump();
            parser.parse(AttrArgValueScope::default())?;
        }
        Ok(())
    }
}

/// Whether the next tokens are a simple path (`a` or `a::b`) that ends at `=`,
/// `,` or `)`, or a `=` missing its key: an argument's key rather than an
/// expression.
fn starts_attr_arg_key<S: TokenStream>(parser: &mut Parser<S>) -> bool {
    const MAX_KEY_TOKENS: usize = 32;
    let tokens = parser.peek_n_non_trivia(MAX_KEY_TOKENS);
    // `= value` is a key-value argument missing its key.
    if tokens.first() == Some(&SyntaxKind::Eq) {
        return true;
    }
    let mut idx = 0;
    loop {
        if tokens.get(idx) != Some(&SyntaxKind::Ident) {
            return false;
        }
        idx += 1;
        match tokens.get(idx) {
            Some(SyntaxKind::Colon2) => idx += 1,
            Some(SyntaxKind::Eq | SyntaxKind::Comma | SyntaxKind::RParen) => return true,
            _ => return false,
        }
    }
}

define_scope! { AttrArgValueScope, AttrArgValue }
impl super::Parse for AttrArgValueScope {
    type Error = Recovery<ErrProof>;

    fn parse<S: TokenStream>(&mut self, parser: &mut Parser<S>) -> Result<(), Self::Error> {
        use crate::parser::lit::{LitScope, is_lit};

        match parser.current_kind() {
            Some(kind) if is_lit(kind) => {
                // Parse a literal as a nested `Lit` node under `AttrArgValue`.
                parser.parse(LitScope::default()).unwrap_infallible();
                Ok(())
            }
            Some(SyntaxKind::Ident) => {
                parser.bump();
                Ok(())
            }
            Some(SyntaxKind::Dollar) if parser.at_quote_hole() => {
                parser.parse(super::expr_atom::QuoteHoleExprScope::default())
            }
            _ => parser.error_and_recover("attribute value must be an ident or literal value"),
        }
    }
}

// Parses an expression value for the `#[attr = <expr>]` form.
//
// This is distinct from `AttrArgValueScope` (used in `#[attr(key = value)]`),
// which intentionally keeps values restricted to ident/literal for now.
define_scope! { AttrValueExprScope, AttrArgValue }
impl super::Parse for AttrValueExprScope {
    type Error = Recovery<ErrProof>;

    fn parse<S: TokenStream>(&mut self, parser: &mut Parser<S>) -> Result<(), Self::Error> {
        super::expr::parse_expr(parser)
    }
}

define_scope! { DocCommentAttrScope, DocCommentAttr }
impl super::Parse for DocCommentAttrScope {
    type Error = Infallible;

    fn parse<S: TokenStream>(&mut self, parser: &mut Parser<S>) -> Result<(), Self::Error> {
        parser.bump_expected(SyntaxKind::DocComment);
        parser.bump_if(SyntaxKind::Newline);
        Ok(())
    }
}
