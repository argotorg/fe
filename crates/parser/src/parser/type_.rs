use std::convert::Infallible;

use super::{
    Checkpoint, ErrProof, Parser, Recovery, define_scope,
    expr::{parse_const_generic_expr, parse_expr},
    param::{CallArgListScope, GenericArgListScope, TraitRefScope},
    parse_list,
    path::{PathScope, is_paren_type_path, is_path_segment},
    token_stream::TokenStream,
};
use crate::{ExpectedKind, ParseError, SyntaxKind};

pub fn parse_type<S: TokenStream>(
    parser: &mut Parser<S>,
    checkpoint: Option<Checkpoint>,
) -> Result<Checkpoint, Recovery<ErrProof>> {
    match parser.current_kind() {
        Some(SyntaxKind::Star | SyntaxKind::Star2) => {
            parser.parse_cp(PtrTypeScope::default(), checkpoint)
        }
        Some(
            SyntaxKind::MutKw | SyntaxKind::MaybeMutKw | SyntaxKind::RefKw | SyntaxKind::OwnKw,
        ) => parser.parse_cp(ModeTypeScope::new(false), checkpoint),
        Some(SyntaxKind::LParen) if is_paren_type_path(parser) => {
            parser.parse_cp(PathTypeScope::default(), checkpoint)
        }
        Some(SyntaxKind::LParen) => parser.parse_cp(TupleTypeScope::default(), checkpoint),
        Some(SyntaxKind::LBracket) => parser.parse_cp(ArrayTypeScope::default(), checkpoint),
        Some(SyntaxKind::TraitKw) => parser.parse_cp(TraitFamilyTypeScope::default(), checkpoint),
        Some(SyntaxKind::IfKw | SyntaxKind::MatchKw) => {
            parser.parse_cp(ExprTypeScope::default(), checkpoint)
        }
        Some(SyntaxKind::Not) => parser
            .parse_cp(NeverTypeScope::default(), checkpoint)
            .map_err(|e| e.into()),
        Some(SyntaxKind::Dollar)
            if !super::expr_atom::quote_hole_followed_by(
                parser,
                &[SyntaxKind::Colon2, SyntaxKind::Lt],
            ) =>
        {
            parser.parse_cp(super::expr_atom::QuoteHoleTypeScope::default(), checkpoint)
        }
        _ => {
            let cp = parser.parse_cp(PathTypeScope::default(), checkpoint)?;
            if parser.current_kind() == Some(SyntaxKind::LParen) {
                parser.parse_cp(CallTypeScope::default(), Some(cp))
            } else {
                Ok(cp)
            }
        }
    }
}

/// Parses a closure parameter type, which may be a mode keyword without its
/// payload type (e.g. `|value: own|`).
pub(crate) fn parse_closure_param_type<S: TokenStream>(
    parser: &mut Parser<S>,
) -> Result<(), Recovery<ErrProof>> {
    if matches!(
        parser.current_kind(),
        Some(SyntaxKind::MutKw | SyntaxKind::MaybeMutKw | SyntaxKind::RefKw | SyntaxKind::OwnKw)
    ) {
        parser.parse(ModeTypeScope::new(true))
    } else {
        parse_type(parser, None).map(|_| ())
    }
}

pub(crate) fn is_type_start(kind: SyntaxKind) -> bool {
    match kind {
        SyntaxKind::Star
        | SyntaxKind::Star2
        | SyntaxKind::SelfTypeKw
        | SyntaxKind::LParen
        | SyntaxKind::LBracket
        | SyntaxKind::TraitKw
        | SyntaxKind::IfKw
        | SyntaxKind::MatchKw
        | SyntaxKind::Dollar => true,
        SyntaxKind::MutKw | SyntaxKind::MaybeMutKw | SyntaxKind::RefKw | SyntaxKind::OwnKw => true,
        kind if is_path_segment(kind) => true,
        _ => false,
    }
}

define_scope!(TraitFamilyTypeScope, TraitFamilyType);
impl super::Parse for TraitFamilyTypeScope {
    type Error = Recovery<ErrProof>;

    fn parse<S: TokenStream>(&mut self, parser: &mut Parser<S>) -> Result<(), Self::Error> {
        parser.bump_expected(SyntaxKind::TraitKw);
        // A trait is named by a path. A qualified type, `<u8 as Eq>`, names none.
        if parser.current_kind() == Some(SyntaxKind::Lt) {
            return parser.or_recover(|parser| {
                Err(ParseError::expected(
                    &[SyntaxKind::TraitRef],
                    None,
                    parser.end_of_prev_token,
                ))
            });
        }
        parser.parse_or_recover(TraitRefScope::default())
    }
}

define_scope!(PtrTypeScope, PtrType);
impl super::Parse for PtrTypeScope {
    type Error = Recovery<ErrProof>;
    fn parse<S: TokenStream>(&mut self, parser: &mut Parser<S>) -> Result<(), Self::Error> {
        parser.set_newline_as_trivia(false);
        parser.expect(&[SyntaxKind::Star, SyntaxKind::Star2], None)?;
        parser.bump();
        parse_type(parser, None).map(|_| ())
    }
}

define_scope!(
    ModeTypeScope {
        allow_missing_inner: bool
    },
    ModeType
);
impl super::Parse for ModeTypeScope {
    type Error = Recovery<ErrProof>;
    fn parse<S: TokenStream>(&mut self, parser: &mut Parser<S>) -> Result<(), Self::Error> {
        parser.set_newline_as_trivia(false);
        parser.expect(
            &[
                SyntaxKind::MutKw,
                SyntaxKind::MaybeMutKw,
                SyntaxKind::RefKw,
                SyntaxKind::OwnKw,
            ],
            None,
        )?;
        parser.bump();
        if self.allow_missing_inner {
            let newline_as_trivia = parser.set_newline_as_trivia(true);
            let missing_inner = matches!(
                parser.current_kind(),
                Some(SyntaxKind::Comma | SyntaxKind::Pipe)
            );
            parser.set_newline_as_trivia(newline_as_trivia);
            if missing_inner {
                return Ok(());
            }
        }
        parse_type(parser, None).map(|_| ())
    }
}

define_scope!(pub(crate) PathTypeScope { no_computed_root: bool }, PathType);
impl super::Parse for PathTypeScope {
    type Error = Recovery<ErrProof>;
    fn parse<S: TokenStream>(&mut self, parser: &mut Parser<S>) -> Result<(), Self::Error> {
        parser.set_newline_as_trivia(false);

        let path_scope = PathScope::new(false, self.no_computed_root);
        parser.or_recover(|p| {
            p.parse(path_scope).map_err(|_| {
                ParseError::expected(&[SyntaxKind::PathType], None, p.end_of_prev_token)
            })
        })?;

        if parser.current_kind() == Some(SyntaxKind::Lt) {
            parser.parse(GenericArgListScope::default())?;
        }
        Ok(())
    }
}

define_scope!(pub(crate) CallTypeScope, CallType);
impl super::Parse for CallTypeScope {
    type Error = Recovery<ErrProof>;
    fn parse<S: TokenStream>(&mut self, parser: &mut Parser<S>) -> Result<(), Self::Error> {
        parser.set_newline_as_trivia(false);
        parser.parse(CallArgListScope::default())?;
        if parser.current_kind() == Some(SyntaxKind::Lt) {
            parser.parse(GenericArgListScope::default())?;
        }
        Ok(())
    }
}

define_scope!(ExprTypeScope, ExprType);
impl super::Parse for ExprTypeScope {
    type Error = Recovery<ErrProof>;
    fn parse<S: TokenStream>(&mut self, parser: &mut Parser<S>) -> Result<(), Self::Error> {
        parser.set_newline_as_trivia(false);
        parse_const_generic_expr(parser)?;
        Ok(())
    }
}

define_scope! { pub(crate) TupleTypeScope, TupleType, (RParen, Comma) }
impl super::Parse for TupleTypeScope {
    type Error = Recovery<ErrProof>;
    fn parse<S: TokenStream>(&mut self, parser: &mut Parser<S>) -> Result<(), Self::Error> {
        parse_list(
            parser,
            false,
            SyntaxKind::TupleType,
            (SyntaxKind::LParen, SyntaxKind::RParen),
            |parser| {
                if super::expr_atom::at_spread_hole(parser) {
                    return parser.parse(super::expr_atom::QuoteHoleTypeScope::new(true));
                }
                parse_type(parser, None)?;
                Ok(())
            },
        )
    }
}

define_scope! { ArrayTypeScope, ArrayType }
impl super::Parse for ArrayTypeScope {
    type Error = Recovery<ErrProof>;

    fn parse<S: TokenStream>(&mut self, parser: &mut Parser<S>) -> Result<(), Self::Error> {
        parser.set_newline_as_trivia(false);
        parser.bump_expected(SyntaxKind::LBracket);

        parser.set_scope_recovery_stack(&[SyntaxKind::SemiColon, SyntaxKind::RBracket]);

        parse_type(parser, None)?;

        if parser.find_and_pop(SyntaxKind::SemiColon, ExpectedKind::Unspecified)? {
            parser.bump();
        }

        parse_expr(parser)?;

        if parser.find_and_pop(
            SyntaxKind::RBracket,
            ExpectedKind::ClosingBracket {
                bracket: SyntaxKind::RBracket,
                parent: SyntaxKind::ArrayType,
            },
        )? {
            parser.bump();
        }
        Ok(())
    }
}

define_scope! {NeverTypeScope, NeverType}
impl super::Parse for NeverTypeScope {
    type Error = Recovery<Infallible>;

    fn parse<S: TokenStream>(&mut self, parser: &mut Parser<S>) -> Result<(), Self::Error> {
        parser.bump_expected(SyntaxKind::Not);
        Ok(())
    }
}
