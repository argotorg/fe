use std::convert::Infallible;

use crate::{
    ParseError, SyntaxKind, TextRange,
    ast::{decode_byte_literal, decode_string_literal},
};

use super::{
    Parser, define_scope,
    token_stream::{LexicalToken, TokenStream},
};

define_scope! { pub(crate) LitScope, Lit }
impl super::Parse for LitScope {
    type Error = Infallible;

    /// Caller is expected to verify that the next token is a literal.
    fn parse<S: TokenStream>(&mut self, parser: &mut Parser<S>) -> Result<(), Self::Error> {
        let token = parser.current_token().expect("literal token");
        assert!(is_lit(token.syntax_kind()));
        let error = match token.syntax_kind() {
            SyntaxKind::String => decode_string_literal(token.text())
                .err()
                .map(|range| ("invalid string escape", range)),
            SyntaxKind::Byte => decode_byte_literal(token.text()).err(),
            _ => None,
        };
        if let Some((msg, range)) = error {
            parser.bump_trivias();
            let start = parser.current_pos;
            parser.add_error(ParseError::Msg(
                msg.to_string(),
                TextRange::new(start + range.start(), start + range.end()),
            ));
        }
        parser.bump();
        Ok(())
    }
}

/// Reports a `ByteString` token in a non-expression literal position (patterns
/// and key-value attribute values). Lexical faults are reported once per token
/// in [`Parser::new`].
pub(crate) fn report_disallowed_byte_string<S: TokenStream>(
    parser: &mut Parser<S>,
    not_allowed_msg: &str,
) {
    debug_assert_eq!(parser.current_kind(), Some(SyntaxKind::ByteString));
    parser.error_msg_on_current_token(not_allowed_msg);
}

pub fn is_scalar_lit(kind: SyntaxKind) -> bool {
    matches!(
        kind,
        SyntaxKind::Int
            | SyntaxKind::TrueKw
            | SyntaxKind::FalseKw
            | SyntaxKind::String
            | SyntaxKind::Byte
    )
}

pub fn is_lit(kind: SyntaxKind) -> bool {
    is_scalar_lit(kind) || kind == SyntaxKind::ByteString
}
