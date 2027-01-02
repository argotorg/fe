use crate::{ExpectedKind, SyntaxKind};

use super::{
    ErrProof, Parser, Recovery,
    attr::parse_attr_list,
    define_scope,
    expr_atom::parse_declaration_list_element,
    func::FuncScope,
    item::parse_vis_restriction,
    param::{ItemBlock, parse_generic_params_opt, parse_where_clause_opt},
    parse_list,
    token_stream::TokenStream,
    type_::parse_type,
};

define_scope! { pub(crate) StructScope, Struct }
impl super::Parse for StructScope {
    type Error = Recovery<ErrProof>;

    fn parse<S: TokenStream>(&mut self, parser: &mut Parser<S>) -> Result<(), Self::Error> {
        parser.bump_expected(SyntaxKind::StructKw);

        parser.set_scope_recovery_stack(&[
            SyntaxKind::Ident,
            SyntaxKind::Lt,
            SyntaxKind::LParen,
            SyntaxKind::WhereKw,
            SyntaxKind::LBrace,
        ]);

        parser.find_and_pop_name(SyntaxKind::Struct)?;

        parser.expect_and_pop_recovery_stack()?;
        parse_generic_params_opt(parser)?;

        parser.expect_and_pop_recovery_stack()?;
        // Tuple struct: `struct Month(pub u8)`, optionally followed by a where
        // clause.
        if parser.current_kind() == Some(SyntaxKind::LParen) {
            parser.parse(TupleFieldDefListScope::default())?;
            return parse_where_clause_opt(parser, ItemBlock::Absent);
        }

        parser.expect_and_pop_recovery_stack()?;
        parse_where_clause_opt(parser, ItemBlock::Required)?;

        if parser.find_and_pop(SyntaxKind::LBrace, ExpectedKind::Body(SyntaxKind::Struct))? {
            parser.parse(RecordFieldDefListScope::default())?;
        }
        Ok(())
    }
}

define_scope! {
    pub(crate) RecordFieldDefListScope,
    RecordFieldDefList,
    (RBrace, Comma, Newline)
}
impl super::Parse for RecordFieldDefListScope {
    type Error = Recovery<ErrProof>;

    fn parse<S: TokenStream>(&mut self, parser: &mut Parser<S>) -> Result<(), Self::Error> {
        parse_list(
            parser,
            true,
            SyntaxKind::RecordFieldDefList,
            (SyntaxKind::LBrace, SyntaxKind::RBrace),
            |parser| {
                parse_declaration_list_element(parser, |parser| {
                    parser.parse(RecordFieldDefScope::new(true))
                })
            },
        )
    }
}

define_scope! { pub(crate) RecordFieldDefScope { allow_unsafe: bool }, RecordFieldDef }
impl super::Parse for RecordFieldDefScope {
    type Error = Recovery<ErrProof>;

    fn parse<S: TokenStream>(&mut self, parser: &mut Parser<S>) -> Result<(), Self::Error> {
        parser.set_newline_as_trivia(false);
        parse_attr_list(parser)?;

        if parser.bump_if(SyntaxKind::PubKw) {
            // Check for visibility restriction: pub(ingot), pub(super), pub(in path)
            if parser.current_kind() == Some(SyntaxKind::LParen) {
                parser.bump(); // (
                parse_vis_restriction(parser);
            }
        }
        // Since the Fe-V2 doesn't support method definition in a struct, we add an
        // ad-hoc check for the method definition in a struct to avoid the confusing
        // error message.
        // The reason that justifies this ad-hoc check is
        // 1. This error is difficult to recover properly with the current parser
        //    design, and the emitted error message is confusing.
        // 2. We anticipate that this error would happen often in the transition period
        //    to Fe-V2.
        if parser.current_kind() == Some(SyntaxKind::FnKw) {
            parser.error_msg_on_current_token("function definition in struct is not allowed");
            let checkpoint = parser.enter::<super::ErrorScope>(None);
            let result = parser.parse(FuncScope::default());
            parser.leave(checkpoint);
            result?;
            return Ok(());
        }

        parser.set_scope_recovery_stack(&[SyntaxKind::Colon]);

        // An `unsafe` field holds a value the type's safe methods trust.
        if matches!(
            parser.peek_n_non_trivia(2).as_slice(),
            [SyntaxKind::UnsafeKw, SyntaxKind::Ident]
        ) || (parser.quote_scope_depth() > 0
            && parser.peek_n_non_trivia(2) == [SyntaxKind::UnsafeKw, SyntaxKind::Dollar])
        {
            if !self.allow_unsafe {
                parser.error_msg_on_current_token(
                    "only struct and enum variant fields can be `unsafe`",
                );
            }
            parser.bump();
        }

        // Optional `mut` marker for fields (e.g. `mut field: Type`)
        parser.bump_if(SyntaxKind::MutKw);

        if !parser.parse_name_hole()?
            && parser.find(
                SyntaxKind::Ident,
                ExpectedKind::Name(SyntaxKind::RecordField),
            )?
        {
            parser.bump();
        }

        if parser.find(
            SyntaxKind::Colon,
            ExpectedKind::TypeSpecifier(SyntaxKind::RecordField),
        )? {
            parser.bump();
            parse_type(parser, None).map(|_| ())?;
        }
        Ok(())
    }
}

define_scope! {
    pub(crate) TupleFieldDefListScope,
    TupleFieldDefList,
    (RParen, Comma)
}
impl super::Parse for TupleFieldDefListScope {
    type Error = Recovery<ErrProof>;

    fn parse<S: TokenStream>(&mut self, parser: &mut Parser<S>) -> Result<(), Self::Error> {
        parse_list(
            parser,
            false,
            SyntaxKind::TupleFieldDefList,
            (SyntaxKind::LParen, SyntaxKind::RParen),
            |parser| parser.parse(TupleFieldDefScope::default()),
        )
    }
}

define_scope! { pub(crate) TupleFieldDefScope, TupleFieldDef }
impl super::Parse for TupleFieldDefScope {
    type Error = Recovery<ErrProof>;

    fn parse<S: TokenStream>(&mut self, parser: &mut Parser<S>) -> Result<(), Self::Error> {
        parse_attr_list(parser)?;

        if parser.bump_if(SyntaxKind::PubKw) {
            // Check for visibility restriction: pub(ingot), pub(super), pub(in path).
            // Unlike record fields, a `(` here may also start a tuple type, as
            // in `struct S(pub (u8, u8))`.
            if matches!(
                parser.peek_two(),
                (
                    Some(SyntaxKind::LParen),
                    Some(SyntaxKind::IngotKw | SyntaxKind::SuperKw | SyntaxKind::InKw)
                )
            ) {
                parser.bump(); // (
                parse_vis_restriction(parser);
            }
        }

        parse_type(parser, None).map(|_| ())
    }
}
