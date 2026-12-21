use std::convert::Infallible;

use unwrap_infallible::UnwrapInfallible;

use crate::{ExpectedKind, SyntaxKind};

use super::{
    ErrProof, Parser, Recovery,
    attr::parse_attr_list,
    define_scope,
    expr::{parse_condition_expr, parse_continuation_expr, parse_expr, parse_expr_no_struct},
    expr_atom::BlockExprScope,
    pat::parse_pat,
    token_stream::TokenStream,
    type_::parse_type,
};

pub fn parse_stmt<S: TokenStream>(parser: &mut Parser<S>) -> Result<(), Recovery<ErrProof>> {
    use SyntaxKind::*;

    // Check for attributes before for statements (for #[unroll])
    let checkpoint = if parser.current_kind() == Some(Pound) {
        parse_attr_list(parser)?
    } else {
        None
    };

    // Attributes parsed at statement position are currently only consumed by
    // `for` statements (#[unroll]/#[unroll(never)]). Report other uses explicitly
    // instead of silently dropping them.
    if checkpoint.is_some() && parser.current_kind() != Some(ForKw) {
        parser.error("statement attributes are only supported on `for` loops");
    }

    match parser.current_kind() {
        Some(LetKw | VarKw) => parser
            .parse_cp(LetStmtScope::default(), checkpoint)
            .map(|_| ()),
        Some(ForKw) => parser
            .parse_cp(ForStmtScope::default(), checkpoint)
            .map(|_| ()),
        Some(WhileKw) => parser
            .parse_cp(WhileStmtScope::default(), checkpoint)
            .map(|_| ()),
        Some(LoopKw) => parser
            .parse_cp(LoopStmtScope::default(), checkpoint)
            .map(|_| ()),
        Some(ContinueKw) => {
            parser
                .parse_cp(ContinueStmtScope::default(), checkpoint)
                .unwrap_infallible();
            Ok(())
        }
        Some(BreakKw) => {
            parser
                .parse_cp(BreakStmtScope::default(), checkpoint)
                .unwrap_infallible();
            Ok(())
        }
        Some(ReturnKw) => parser
            .parse_cp(ReturnStmtScope::default(), checkpoint)
            .map(|_| ()),
        Some(YieldKw) => parser
            .parse_cp(YieldStmtScope::default(), checkpoint)
            .map(|_| ()),
        _ => parser
            .parse_cp(ExprStmtScope::default(), checkpoint)
            .map(|_| ()),
    }
}

define_scope! { LetStmtScope, LetStmt }
impl super::Parse for LetStmtScope {
    type Error = Recovery<ErrProof>;

    fn parse<S: TokenStream>(&mut self, parser: &mut Parser<S>) -> Result<(), Self::Error> {
        use SyntaxKind::*;
        let is_var = parser.bump_if(VarKw);
        if !is_var {
            parser.bump_expected(LetKw);
        }
        parser.set_newline_as_trivia(false);
        let misuse = match (is_var, parser.current_kind()) {
            (false, Some(MutKw)) => Some(
                "`let mut` is not Fe: `var x = …` binds a mutable value, and `let x = mut p` a mutable access",
            ),
            (false, Some(RefKw)) => {
                Some("a read access is bound by `let x = ref p`, with `ref` on the initializer")
            }
            (true, Some(Ident)) | (false, _) => None,
            (true, Some(Dollar)) if parser.at_quote_hole() => None,
            (true, _) => Some("`var` binds a single name; destructure with `let (var a, b) = …`"),
        };
        if let Some(msg) = misuse {
            parser.error_msg_on_current_token(msg);
        }
        parse_pat(parser)?;

        if parser.current_kind() == Some(SyntaxKind::Colon) {
            parser.bump_expected(SyntaxKind::Colon);
            parse_type(parser, None)?;
        }

        if parser.bump_if(SyntaxKind::Eq) {
            parse_continuation_expr(parser)?;
            if parser.bump_if(SyntaxKind::ElseKw) {
                parser.parse(BlockExprScope::default())?;
            }
        }
        Ok(())
    }
}

define_scope! { ForStmtScope, ForStmt }
impl super::Parse for ForStmtScope {
    type Error = Recovery<ErrProof>;

    fn parse<S: TokenStream>(&mut self, parser: &mut Parser<S>) -> Result<(), Self::Error> {
        parser.bump_expected(SyntaxKind::ForKw);

        parser.set_scope_recovery_stack(&[SyntaxKind::InKw, SyntaxKind::Ident, SyntaxKind::LBrace]);
        parse_pat(parser)?;

        if parser.find_and_pop(SyntaxKind::InKw, ExpectedKind::Unspecified)? {
            parser.bump();
        }
        parse_expr_no_struct(parser)?;

        // pop `Ident` recovery token, which is only included because it solves a contrived test case
        parser.pop_recovery_stack();

        if parser.find_and_pop(SyntaxKind::LBrace, ExpectedKind::Body(SyntaxKind::ForStmt))? {
            parser.parse(BlockExprScope::default())?;
        }
        Ok(())
    }
}

define_scope! { WhileStmtScope, WhileStmt }
impl super::Parse for WhileStmtScope {
    type Error = Recovery<ErrProof>;

    fn parse<S: TokenStream>(&mut self, parser: &mut Parser<S>) -> Result<(), Self::Error> {
        parser.bump_expected(SyntaxKind::WhileKw);

        parser.set_scope_recovery_stack(&[SyntaxKind::LBrace]);
        parse_condition_expr(parser)?;

        if parser.find_and_pop(
            SyntaxKind::LBrace,
            ExpectedKind::Body(SyntaxKind::WhileStmt),
        )? {
            parser.parse(BlockExprScope::default())?;
        }
        Ok(())
    }
}

define_scope! { LoopStmtScope, LoopStmt }
impl super::Parse for LoopStmtScope {
    type Error = Recovery<ErrProof>;

    fn parse<S: TokenStream>(&mut self, parser: &mut Parser<S>) -> Result<(), Self::Error> {
        parser.bump_expected(SyntaxKind::LoopKw);

        if parser.find(SyntaxKind::LBrace, ExpectedKind::Body(SyntaxKind::LoopStmt))? {
            parser.parse(BlockExprScope::default())?;
        }
        Ok(())
    }
}

define_scope! { ContinueStmtScope, ContinueStmt }
impl super::Parse for ContinueStmtScope {
    type Error = Infallible;

    fn parse<S: TokenStream>(&mut self, parser: &mut Parser<S>) -> Result<(), Self::Error> {
        parser.bump_expected(SyntaxKind::ContinueKw);
        Ok(())
    }
}

define_scope! { BreakStmtScope, BreakStmt }
impl super::Parse for BreakStmtScope {
    type Error = Infallible;

    fn parse<S: TokenStream>(&mut self, parser: &mut Parser<S>) -> Result<(), Self::Error> {
        parser.bump_expected(SyntaxKind::BreakKw);
        Ok(())
    }
}

define_scope! { ReturnStmtScope, ReturnStmt }
impl super::Parse for ReturnStmtScope {
    type Error = Recovery<ErrProof>;

    fn parse<S: TokenStream>(&mut self, parser: &mut Parser<S>) -> Result<(), Self::Error> {
        parser.bump_expected(SyntaxKind::ReturnKw);
        parser.set_newline_as_trivia(false);

        if !matches!(
            parser.current_kind(),
            None | Some(SyntaxKind::Newline | SyntaxKind::RBrace | SyntaxKind::Comma)
        ) {
            parse_expr(parser)?;
        }
        Ok(())
    }
}

define_scope! { YieldStmtScope, YieldStmt }
impl super::Parse for YieldStmtScope {
    type Error = Recovery<ErrProof>;

    fn parse<S: TokenStream>(&mut self, parser: &mut Parser<S>) -> Result<(), Self::Error> {
        parser.bump_expected(SyntaxKind::YieldKw);
        parser.set_newline_as_trivia(false);
        parse_expr(parser)
    }
}

define_scope! { ExprStmtScope, ExprStmt }
impl super::Parse for ExprStmtScope {
    type Error = Recovery<ErrProof>;

    fn parse<S: TokenStream>(&mut self, parser: &mut Parser<S>) -> Result<(), Self::Error> {
        parse_expr(parser)
    }
}
