use super::{
    Checkpoint, ErrProof, Parser, Recovery,
    attr::{self, parse_attr_list, parse_inner_attr_list},
    define_scope,
    expr::parse_expr,
    expr_atom::{BlockExprScope, parse_declaration_list_element},
    func::FuncDefScope,
    param::{
        FuncParamListScope, ItemBlock, TraitRefScope, TypeBoundListScope, parse_generic_params_opt,
        parse_where_clause_opt,
    },
    parse_list,
    path::PathScope,
    struct_::{RecordFieldDefListScope, RecordFieldDefScope},
    token_stream::{LexicalToken, TokenStream},
    type_::{TupleTypeScope, parse_type},
    use_tree::{UsePathScope, UseTreeScope},
};
use crate::{
    ExpectedKind, ParseError, SyntaxKind, TextRange,
    parser::{
        func::{FuncScope, UsesClauseScope},
        pat::parse_recv_arm_pat,
    },
};

define_scope! {
    #[doc(hidden)]
    pub ItemListScope {inside_mod: bool},
    ItemList,
    (
        ModKw,
        FnKw,
        StructKw,
        ContractKw,
        EnumKw,
        TraitKw,
        ImplKw,
        UseKw,
        ConstKw,
        StaticAssertKw,
        ExternKw,
        TypeKw,
        PubKw,
        UnsafeKw,
        DocComment,
        Pound
    )
}
impl super::Parse for ItemListScope {
    type Error = Recovery<ErrProof>;

    fn parse<S: TokenStream>(&mut self, parser: &mut Parser<S>) -> Result<(), Self::Error> {
        use crate::SyntaxKind::*;

        if self.inside_mod {
            parser.bump_expected(LBrace);
            parser.set_scope_recovery_stack(&[RBrace]);
        }

        parse_inner_attr_list(parser)?;

        loop {
            parser.set_newline_as_trivia(true);
            if self.inside_mod && parser.bump_if(RBrace) {
                break;
            }
            if parser.current_kind().is_none() {
                if self.inside_mod {
                    parser.add_error(crate::ParseError::expected(
                        &[RBrace],
                        Some(ExpectedKind::ClosingBracket {
                            bracket: RBrace,
                            parent: Mod,
                        }),
                        parser.current_pos,
                    ));
                }
                break;
            }

            let start = parser.token_pos;
            let ok = if self.inside_mod && parser.quote_scope_depth() > 0 && parser.at_quote_hole()
            {
                parser.parse_ok(super::expr_atom::QuoteHoleScope::new(true))?
            } else {
                parser.parse_ok(ItemScope::default())?
            };
            if parser.current_kind().is_none() || (self.inside_mod && parser.bump_if(RBrace)) {
                break;
            }
            if ok {
                parser.set_newline_as_trivia(false);
                if parser.find(
                    Newline,
                    ExpectedKind::Separator {
                        separator: Newline,
                        element: Item,
                    },
                )? {
                    parser.bump();
                }
            } else if parser.token_pos == start {
                // Recovery stopped at a token that starts no item, so the next
                // iteration would stop at it again. `ItemScope` consumes every
                // token in this scope's recovery set, so this is a parser bug;
                // consume the token anyway rather than loop without end.
                debug_assert!(false, "no item starts at {:?}", parser.current_kind());
                parser.unexpected_token_error("unexpected token, expected an item".into());
            }
        }
        Ok(())
    }
}

define_scope! {
    #[doc(hidden)]
    pub(super) ItemScope,
    Item
}
impl super::Parse for ItemScope {
    type Error = Recovery<ErrProof>;

    fn parse<S: TokenStream>(&mut self, parser: &mut Parser<S>) -> Result<(), Self::Error> {
        use crate::SyntaxKind::*;

        let mut checkpoint = attr::parse_attr_list(parser)?;
        let modifiers = parse_item_modifiers(parser, &mut checkpoint);

        if at_carried_item(parser) {
            if checkpoint.is_none() {
                checkpoint = Some(parser.checkpoint_after_trivias());
            }
            parser.bump_as(Some(CarryKw));
        }

        if modifiers.is_unsafe
            && !is_fn_item_head(parser)
            && !matches!(parser.current_kind(), Some(TraitKw | ImplKw))
        {
            parser.error("expected `fn`, `trait` or `impl` after `unsafe` keyword");
        } else if modifiers.is_pub
            && matches!(
                parser.current_kind(),
                Some(ImplKw | ExternKw | StaticAssertKw)
            )
        {
            let error_msg = format!(
                "`pub` can't be used for `{}`",
                parser.current_token().unwrap().text()
            );
            parser.error(&error_msg);
        }

        parser.expect(
            &[
                ModKw,
                FnKw,
                StructKw,
                ContractKw,
                MsgKw,
                EnumKw,
                TraitKw,
                ImplKw,
                UseKw,
                ConstKw,
                StaticAssertKw,
                ExternKw,
                TypeKw,
            ],
            Some(ExpectedKind::Syntax(SyntaxKind::Item)),
        )?;

        match parser.current_kind() {
            Some(ModKw) => parser.parse_cp(ModScope::default(), checkpoint),
            Some(FnKw) => parser.parse_cp(FuncScope::new(quoted_fn_scope(parser)), checkpoint),
            Some(StructKw) => parser.parse_cp(super::struct_::StructScope::default(), checkpoint),
            Some(ContractKw) => parser.parse_cp(ContractScope::default(), checkpoint),
            Some(MsgKw) => parser.parse_cp(MsgScope::default(), checkpoint),
            Some(EnumKw) => parser.parse_cp(EnumScope::default(), checkpoint),
            Some(TraitKw) => parser.parse_cp(TraitScope::default(), checkpoint),
            Some(ImplKw) => parser.parse_cp(ImplScope::new(modifiers.is_unsafe), checkpoint),
            Some(UseKw) => parser.parse_cp(UseScope::default(), checkpoint),
            Some(ConstKw) => {
                if is_fn_item_head(parser) {
                    parser.parse_cp(FuncScope::new(quoted_fn_scope(parser)), checkpoint)
                } else {
                    parser.parse_cp(ConstScope::default(), checkpoint)
                }
            }
            Some(StaticAssertKw) => parser.parse_cp(StaticAssertScope::default(), checkpoint),
            Some(ExternKw) => parser.parse_cp(ExternScope::default(), checkpoint),
            Some(TypeKw) => parser.parse_cp(TypeAliasScope::default(), checkpoint),
            _ => unreachable!(),
        }?;

        Ok(())
    }
}

/// A standalone item template can become a module item or a trait member.
fn quoted_fn_scope<S: TokenStream>(parser: &Parser<S>) -> FuncDefScope {
    let mut parents = parser.parents.iter().rev().skip(1).map(|entry| entry.kind);
    match parents.next() {
        Some(SyntaxKind::QuoteItemList) => FuncDefScope::QuoteItem,
        Some(SyntaxKind::BlockExpr) if parents.next() == Some(SyntaxKind::QuoteExpr) => {
            FuncDefScope::Impl
        }
        _ => FuncDefScope::Normal,
    }
}

/// `carry` starts an item only before a struct or enum on the same line.
/// A standalone expression called `carry` may precede a local declaration.
pub(super) fn at_carried_item<S: TokenStream>(parser: &mut Parser<S>) -> bool {
    parser.is_ident("carry")
        && parser.dry_run(|parser| {
            parser.bump();
            matches!(
                parser.current_kind_same_line(),
                Some(SyntaxKind::StructKw | SyntaxKind::EnumKw)
            )
        })
}

fn is_fn_item_head<S: TokenStream>(parser: &mut Parser<S>) -> bool {
    match parser.current_kind() {
        Some(SyntaxKind::FnKw) => true,
        Some(SyntaxKind::ConstKw) => matches!(
            parser.peek_n_non_trivia(2).as_slice(),
            [SyntaxKind::ConstKw, SyntaxKind::FnKw]
        ),
        _ => false,
    }
}

#[derive(Debug, Clone, Copy, Default, PartialEq, Eq)]
pub(super) enum ParsedVis {
    #[default]
    Private,
    Public,
    PubIngot,
    PubSuper,
    PubIn,
}

#[derive(Debug, Clone, Copy, Default)]
struct ItemModifiers {
    is_pub: bool,
    is_unsafe: bool,
}

/// Parse a visibility restriction after `pub(`: `ingot)`, `super)`, or `in path)`.
/// The `pub` keyword and `(` have already been bumped. Emits a `VisRestriction`
/// CST node wrapping the restriction tokens and closing `)`.
pub(super) fn parse_vis_restriction<S: TokenStream>(parser: &mut Parser<S>) -> ParsedVis {
    let cp = parser.checkpoint();

    let vis = match parser.current_kind() {
        Some(SyntaxKind::IngotKw) => {
            parser.bump();
            ParsedVis::PubIngot
        }
        Some(SyntaxKind::SuperKw) => {
            parser.bump();
            ParsedVis::PubSuper
        }
        Some(SyntaxKind::InKw) => {
            parser.error_msg_on_current_token(
                "`pub(in path)` is not yet supported; use `pub(ingot)` or `pub(super)`",
            );
            parser.bump();
            // Parse the module path so the CST is well-formed for future use.
            let _ = parser.parse(UsePathScope::default());
            ParsedVis::PubIn
        }
        _ => {
            parser.error_msg_on_current_token("expected `ingot`, `super`, or `in` after `pub(`");
            ParsedVis::Public
        }
    };

    // Expect closing `)`
    if !parser.bump_if(SyntaxKind::RParen) {
        parser.error_msg_on_current_token("expected `)` to close visibility restriction");
    }

    if !parser.is_dry_run() {
        parser
            .builder
            .start_node_at(cp, SyntaxKind::VisRestriction.into());
        parser.builder.finish_node();
    }

    vis
}

fn parse_item_modifiers<S: TokenStream>(
    parser: &mut Parser<S>,
    checkpoint: &mut Option<Checkpoint>,
) -> ItemModifiers {
    let mut modifiers = ItemModifiers::default();

    loop {
        match parser.current_kind() {
            Some(SyntaxKind::PubKw) => {
                if checkpoint.is_none() {
                    *checkpoint = Some(parser.checkpoint_after_trivias());
                }

                if modifiers.is_pub {
                    parser.unexpected_token_error(format!(
                        "duplicate {} modifier",
                        SyntaxKind::PubKw.describe(),
                    ));
                } else if modifiers.is_unsafe {
                    parser
                        .unexpected_token_error("`pub` modifier must come before `unsafe`".into());
                    modifiers.is_pub = true;
                } else {
                    parser.bump();
                    modifiers.is_pub = true;

                    // Check for visibility restriction: pub(ingot), pub(super), pub(in path).
                    // The return value is discarded — parse_vis_restriction's main
                    // job is emitting the VisRestriction CST node. Actual visibility
                    // is determined during HIR lowering from the CST.
                    if parser.current_kind() == Some(SyntaxKind::LParen) {
                        parser.bump(); // (
                        let _ = parse_vis_restriction(parser);
                    }
                }
            }
            Some(SyntaxKind::UnsafeKw) => {
                if checkpoint.is_none() {
                    *checkpoint = Some(parser.checkpoint_after_trivias());
                }

                if modifiers.is_unsafe {
                    parser.unexpected_token_error(format!(
                        "duplicate {} modifier",
                        SyntaxKind::UnsafeKw.describe(),
                    ));
                } else {
                    parser.bump();
                    modifiers.is_unsafe = true;
                }
            }
            _ => break,
        }
    }

    modifiers
}

define_scope! { ModScope, Mod }
impl super::Parse for ModScope {
    type Error = Recovery<ErrProof>;

    fn parse<S: TokenStream>(&mut self, parser: &mut Parser<S>) -> Result<(), Self::Error> {
        parser.bump_expected(SyntaxKind::ModKw);

        parser.set_scope_recovery_stack(&[
            SyntaxKind::Ident,
            SyntaxKind::LBrace,
            SyntaxKind::RBrace,
        ]);

        parser.find_and_pop_name(SyntaxKind::Mod)?;
        if starts_with_provider(parser) {
            parser.parse(WithProviderScope::default())?;
            parser.pop_recovery_stack();
            parser.pop_recovery_stack();
            let newline_as_trivia = parser.set_newline_as_trivia(false);
            let trailing_kind = parser.current_kind();
            parser.set_newline_as_trivia(newline_as_trivia);
            if trailing_kind == Some(SyntaxKind::Eq) {
                parser.error("generated `mod` cannot have both `with (...)` and `= <expr>`");
                parser.bump();
                let _ = parse_expr(parser);
            }
            let newline_as_trivia = parser.set_newline_as_trivia(false);
            let trailing_kind = parser.current_kind();
            parser.set_newline_as_trivia(newline_as_trivia);
            if trailing_kind == Some(SyntaxKind::WhereKw) {
                parser.error("generated `mod` cannot have a `where` clause");
                parse_where_clause_opt(parser, ItemBlock::Absent)?;
            }
            let newline_as_trivia = parser.set_newline_as_trivia(false);
            let has_trailing_brace = parser.current_kind() == Some(SyntaxKind::LBrace);
            parser.set_newline_as_trivia(newline_as_trivia);
            if has_trailing_brace {
                parser.error("generated `mod` cannot have a body `{ ... }`");
                parser.parse(ItemListScope::new(true))?;
            }
            return Ok(());
        }
        if parser.current_kind() == Some(SyntaxKind::Eq) {
            parser.bump();
            parser.pop_recovery_stack();
            parser.pop_recovery_stack();
            parse_expr(parser)?;
            let trailing_kind = parser.current_kind_same_line();
            let has_trailing_provider =
                trailing_kind == Some(SyntaxKind::Ident) && starts_with_provider(parser);
            if has_trailing_provider {
                parser.error("generated `mod` cannot have both `= <expr>` and `with (...)`");
                parser.parse(WithProviderScope::default())?;
                return Ok(());
            }
            if trailing_kind == Some(SyntaxKind::WhereKw) {
                parser.error("generated `mod` cannot have a `where` clause");
                parse_where_clause_opt(parser, ItemBlock::Absent)?;
            }
            if parser.current_kind_same_line() == Some(SyntaxKind::LBrace) {
                parser.error("generated `mod` cannot have a body `{ ... }`");
                parser.parse(ItemListScope::new(true))?;
            }
            return Ok(());
        }
        if parser.current_kind() == Some(SyntaxKind::WhereKw) {
            parser.error("generated `mod` cannot have a `where` clause");
            parse_where_clause_opt(parser, ItemBlock::Absent)?;
            if starts_with_provider(parser) {
                parser.parse(WithProviderScope::default())?;
                parser.pop_recovery_stack();
                parser.pop_recovery_stack();
                return Ok(());
            }
        }
        if parser.find_and_pop(SyntaxKind::LBrace, ExpectedKind::Body(SyntaxKind::Mod))? {
            parser.parse(ItemListScope::new(true))?;
        }
        Ok(())
    }
}

define_scope! { ContractScope, Contract }
impl super::Parse for ContractScope {
    type Error = Recovery<ErrProof>;

    fn parse<S: TokenStream>(&mut self, parser: &mut Parser<S>) -> Result<(), Self::Error> {
        parser.bump_expected(SyntaxKind::ContractKw);

        parser.set_scope_recovery_stack(&[
            SyntaxKind::Ident,
            SyntaxKind::UsesKw,
            SyntaxKind::LBrace,
        ]);

        parser.find_and_pop_name(SyntaxKind::Contract)?;

        // Contracts have no generic parameters. Report a written list as such
        // and parse it into an error node, so the body still parses instead of
        // failing with "contract definition requires a body".
        if parser.current_kind() == Some(SyntaxKind::Lt) {
            parser.bump_trivias();
            let start = parser.current_pos;
            let checkpoint = parser.enter::<super::ErrorScope>(None);
            let result = parse_generic_params_opt(parser);
            parser.leave(checkpoint);
            parser.add_error(ParseError::Msg(
                "contracts cannot have generic parameters".into(),
                TextRange::new(start, parser.end_of_prev_token),
            ));
            result?;
        }

        // Optional `uses` clause after the contract name
        if parser.current_kind() == Some(SyntaxKind::UsesKw) {
            parser.parse(UsesClauseScope::default())?;
        }
        parser.pop_recovery_stack(); // remove `UsesKw` from recovery stack

        if parser.find_and_pop(SyntaxKind::LBrace, ExpectedKind::Body(SyntaxKind::Contract))? {
            parser.bump_expected(SyntaxKind::LBrace);

            parser.parse(ContractFieldsScope::default())?;

            // Optional `init` block (possibly preceded by attributes). If the
            // leading attributes actually belong to the first `recv` block, we
            // must reuse the same checkpoint instead of dropping it here.
            let mut checkpoint = parse_attr_list(parser)?;
            if parser.is_ident("init") {
                parser.parse_cp(ContractInitScope::default(), checkpoint)?;
                checkpoint = parse_attr_list(parser)?;
            }

            // Zero or more `recv` blocks (each possibly preceded by attributes)
            loop {
                if parser.is_ident("recv") {
                    parser.parse_cp(ContractRecvScope::default(), checkpoint)?;
                    checkpoint = parse_attr_list(parser)?;
                } else {
                    break;
                }
            }

            // If trailing attributes were consumed but no init/recv follows,
            // emit a parse error so they don't silently vanish.
            if checkpoint.is_some() {
                let _ =
                    parser.error_msg_on_current_token("expected `init` or `recv` after attribute");
            }

            parser.bump_or_recover(
                SyntaxKind::RBrace,
                "expected `}` to close the contract body",
            )?;
        }
        Ok(())
    }
}

// Parses the leading contract fields inside the contract body.
// Comma separators are optional; items can be delimited by commas or newlines.
define_scope! { ContractFieldsScope, SyntaxKind::ContractFields }
impl super::Parse for ContractFieldsScope {
    type Error = Recovery<ErrProof>;

    fn parse<S: TokenStream>(&mut self, parser: &mut Parser<S>) -> Result<(), Self::Error> {
        // Keep consuming field definitions while they parse cleanly.
        // Stop when we reach `init`, `recv`, or `}`.
        loop {
            // Stop conditions
            match parser.current_kind() {
                Some(SyntaxKind::RBrace) | None => break,
                Some(SyntaxKind::Pound) | Some(SyntaxKind::DocComment) => {
                    // Lookahead: break only if the attribute/doc comment is followed by
                    // `init` or `recv`, otherwise it's a field attribute
                    // (e.g. `#[field_attr] total: u256`).
                    let is_init_or_recv_attr = parser.dry_run(|p| {
                        let _ = attr::parse_attr_list(p);
                        p.is_ident("init") || p.is_ident("recv")
                    });
                    if is_init_or_recv_attr {
                        break;
                    }
                }
                Some(SyntaxKind::Ident)
                    if matches!(parser.current_token().unwrap().text(), "init" | "recv") =>
                {
                    break;
                }
                _ => {}
            }

            parse_declaration_list_element(parser, |parser| {
                parser.parse(RecordFieldDefScope::new(false))
            })?;

            // Optional comma between fields
            let _ = parser.bump_if(SyntaxKind::Comma);
        }
        Ok(())
    }
}

// Parses the `init` block within a contract.
define_scope! { ContractInitScope, SyntaxKind::ContractInit }
impl super::Parse for ContractInitScope {
    type Error = Recovery<ErrProof>;

    fn parse<S: TokenStream>(&mut self, parser: &mut Parser<S>) -> Result<(), Self::Error> {
        debug_assert!(parser.is_ident("init"));
        // bump `init`
        parser.bump();

        // Parameter list
        if parser.current_kind() == Some(SyntaxKind::LParen) {
            parser.parse(FuncParamListScope::new(false))?;
        }

        // Optional `uses` clause
        let nt = parser.set_newline_as_trivia(true);
        if parser.current_kind() == Some(SyntaxKind::UsesKw) {
            parser.parse(UsesClauseScope::default())?;
        }
        parser.set_newline_as_trivia(nt);

        // Body block
        if parser.current_kind() == Some(SyntaxKind::LBrace) {
            parser.parse(BlockExprScope::default())?;
        }
        Ok(())
    }
}

// Parses a `recv` block within a contract, in either form:
// - `recv Type { ... }`
// - `recv { ... }`
define_scope! { ContractRecvScope, SyntaxKind::ContractRecv }
impl super::Parse for ContractRecvScope {
    type Error = Recovery<ErrProof>;

    fn parse<S: TokenStream>(&mut self, parser: &mut Parser<S>) -> Result<(), Self::Error> {
        debug_assert!(parser.is_ident("recv"));
        parser.bump();

        // Optional message root path before the block
        if parser.current_kind() != Some(SyntaxKind::LBrace) {
            parser.or_recover(|p| p.parse(PathScope::default()))?;
        }

        if parser.current_kind() == Some(SyntaxKind::LBrace) {
            parser.parse(RecvArmListScope::default())?;
        }
        Ok(())
    }
}

define_scope! { pub(super) RecvArmListScope, RecvArmList }
impl super::Parse for RecvArmListScope {
    type Error = Recovery<ErrProof>;

    fn parse<S: TokenStream>(&mut self, parser: &mut Parser<S>) -> Result<(), Self::Error> {
        parser.bump_expected(SyntaxKind::LBrace);
        while parser.current_kind() != Some(SyntaxKind::RBrace) && parser.current_kind().is_some() {
            super::expr_atom::parse_declaration_list_element(parser, |parser| {
                parser.parse(RecvArmScope::default())
            })?;
        }
        parser.bump_or_recover(SyntaxKind::RBrace, "expected `}` to close recv block")?;
        Ok(())
    }
}

// Parses: `Pattern -> RetTy uses (...) { body }`
define_scope! { RecvArmScope, RecvArm }
impl super::Parse for RecvArmScope {
    type Error = Recovery<ErrProof>;

    fn parse<S: TokenStream>(&mut self, parser: &mut Parser<S>) -> Result<(), Self::Error> {
        parse_attr_list(parser)?;

        parser.set_newline_as_trivia(false);

        parse_recv_arm_pat(parser)?;

        parser.set_newline_as_trivia(true);

        // Optional return type
        if parser.bump_if(SyntaxKind::Arrow) {
            parse_type(parser, None)?;
        }

        // Optional uses clause
        if parser.current_kind() == Some(SyntaxKind::UsesKw) {
            parser.parse(UsesClauseScope::default())?;
        }

        // Body block
        if parser.current_kind() == Some(SyntaxKind::LBrace) {
            parser.parse(BlockExprScope::default())?;
        }

        Ok(())
    }
}
define_scope! { MsgScope, Msg }
impl super::Parse for MsgScope {
    type Error = Recovery<ErrProof>;

    fn parse<S: TokenStream>(&mut self, parser: &mut Parser<S>) -> Result<(), Self::Error> {
        parser.bump_expected(SyntaxKind::MsgKw);

        parser.set_scope_recovery_stack(&[SyntaxKind::Ident, SyntaxKind::LBrace]);

        parser.find_and_pop_name(SyntaxKind::Msg)?;
        if parser.find_and_pop(SyntaxKind::LBrace, ExpectedKind::Body(SyntaxKind::Msg))? {
            parser.parse(MsgVariantListScope::default())?;
        }
        Ok(())
    }
}

define_scope! { pub(super) MsgVariantListScope, MsgVariantList, (Comma, RBrace) }
impl super::Parse for MsgVariantListScope {
    type Error = Recovery<ErrProof>;

    fn parse<S: TokenStream>(&mut self, parser: &mut Parser<S>) -> Result<(), Self::Error> {
        parse_list(
            parser,
            true,
            SyntaxKind::MsgVariantList,
            (SyntaxKind::LBrace, SyntaxKind::RBrace),
            |parser| {
                super::expr_atom::parse_declaration_list_element(parser, |parser| {
                    parser.parse(MsgVariantScope::default())
                })
            },
        )
    }
}

define_scope! { MsgVariantScope, MsgVariant }
impl super::Parse for MsgVariantScope {
    type Error = Recovery<ErrProof>;

    fn parse<S: TokenStream>(&mut self, parser: &mut Parser<S>) -> Result<(), Self::Error> {
        parser.set_newline_as_trivia(false);

        // Parse attribute list
        parse_attr_list(parser)?;

        // Parse variant name
        if !parser.parse_name_hole()? {
            parser.bump_or_recover(SyntaxKind::Ident, "expected identifier for message variant")?;
        }

        // Parse optional parameters
        if parser.current_kind() == Some(SyntaxKind::LBrace) {
            parser.parse(MsgVariantParamsScope::default())?;
        }

        // Parse optional return type
        if parser.bump_if(SyntaxKind::Arrow) {
            parse_type(parser, None)?;
        }

        Ok(())
    }
}

define_scope! { MsgVariantParamsScope, MsgVariantParams, (Comma, RBrace) }
impl super::Parse for MsgVariantParamsScope {
    type Error = Recovery<ErrProof>;

    fn parse<S: TokenStream>(&mut self, parser: &mut Parser<S>) -> Result<(), Self::Error> {
        parse_list(
            parser,
            true,
            SyntaxKind::MsgVariantParams,
            (SyntaxKind::LBrace, SyntaxKind::RBrace),
            |parser| {
                parse_declaration_list_element(parser, |parser| {
                    parser.parse(RecordFieldDefScope::new(false))
                })
            },
        )
    }
}

define_scope! { EnumScope, Enum }
impl super::Parse for EnumScope {
    type Error = Recovery<ErrProof>;

    fn parse<S: TokenStream>(&mut self, parser: &mut Parser<S>) -> Result<(), Self::Error> {
        parser.bump_expected(SyntaxKind::EnumKw);

        parser.set_scope_recovery_stack(&[
            SyntaxKind::Ident,
            SyntaxKind::Lt,
            SyntaxKind::WhereKw,
            SyntaxKind::LBrace,
        ]);

        parser.find_and_pop_name(SyntaxKind::Enum)?;

        parser.pop_recovery_stack();
        parse_generic_params_opt(parser)?;

        parser.pop_recovery_stack();
        parse_where_clause_opt(parser, ItemBlock::Required)?;

        if parser.find_and_pop(SyntaxKind::LBrace, ExpectedKind::Body(SyntaxKind::Enum))? {
            parser.parse(VariantDefListScope::default())?;
        }
        Ok(())
    }
}

define_scope! { pub(super) VariantDefListScope, VariantDefList, (Comma, RBrace) }
impl super::Parse for VariantDefListScope {
    type Error = Recovery<ErrProof>;

    fn parse<S: TokenStream>(&mut self, parser: &mut Parser<S>) -> Result<(), Self::Error> {
        parse_list(
            parser,
            true,
            SyntaxKind::VariantDefList,
            (SyntaxKind::LBrace, SyntaxKind::RBrace),
            |parser| {
                parse_declaration_list_element(parser, |parser| {
                    parser.parse(VariantDefScope::default())
                })
            },
        )
    }
}

define_scope! { VariantDefScope, VariantDef }
impl super::Parse for VariantDefScope {
    type Error = Recovery<ErrProof>;
    fn parse<S: TokenStream>(&mut self, parser: &mut Parser<S>) -> Result<(), Self::Error> {
        parse_attr_list(parser)?;
        if !parser.parse_name_hole()? {
            parser.bump_or_recover(SyntaxKind::Ident, "expected ident for the variant name")?;
        }

        if parser.current_kind() == Some(SyntaxKind::LParen) {
            parser.parse(TupleTypeScope::default())?;
        } else if parser.current_kind() == Some(SyntaxKind::LBrace) {
            parser.parse(RecordFieldDefListScope::default())?;
        }
        Ok(())
    }
}

define_scope! { TraitScope, Trait }
impl super::Parse for TraitScope {
    type Error = Recovery<ErrProof>;

    fn parse<S: TokenStream>(&mut self, parser: &mut Parser<S>) -> Result<(), Self::Error> {
        parser.bump_expected(SyntaxKind::TraitKw);
        parser.set_scope_recovery_stack(&[
            SyntaxKind::Ident,
            SyntaxKind::Lt,
            SyntaxKind::Colon,
            SyntaxKind::WhereKw,
            SyntaxKind::LBrace,
        ]);
        parser.find_and_pop_name(SyntaxKind::Trait)?;

        parser.expect_and_pop_recovery_stack()?;
        parse_generic_params_opt(parser)?;

        parser.expect_and_pop_recovery_stack()?;
        if parser.current_kind() == Some(SyntaxKind::Colon) {
            parser.parse(SuperTraitListScope::default())?;
        }

        parser.expect_and_pop_recovery_stack()?;
        parse_where_clause_opt(parser, ItemBlock::Required)?;

        if parser.find(SyntaxKind::LBrace, ExpectedKind::Body(SyntaxKind::Trait))? {
            parser.parse(TraitItemListScope::default())?;
        }
        Ok(())
    }
}

define_scope! {SuperTraitListScope, SuperTraitList, (Plus)}
impl super::Parse for SuperTraitListScope {
    type Error = Recovery<ErrProof>;

    fn parse<S: TokenStream>(&mut self, parser: &mut Parser<S>) -> Result<(), Self::Error> {
        parser.bump_expected(SyntaxKind::Colon);
        loop {
            parser.parse_or_recover(TraitRefScope::default())?;
            if !parser.bump_if(SyntaxKind::Plus) {
                break;
            }
        }
        Ok(())
    }
}

define_scope! { TraitItemListScope, TraitItemList, (RBrace, Newline, UnsafeKw, FnKw, TypeKw, ConstKw, UsesKw) }
impl super::Parse for TraitItemListScope {
    type Error = Recovery<ErrProof>;

    fn parse<S: TokenStream>(&mut self, parser: &mut Parser<S>) -> Result<(), Self::Error> {
        parse_trait_item_block(parser, FuncDefScope::TraitDef)
    }
}

define_scope! { pub(super) TraitTypeItemScope, TraitTypeItem }
impl super::Parse for TraitTypeItemScope {
    type Error = Recovery<ErrProof>;

    fn parse<S: TokenStream>(&mut self, parser: &mut Parser<S>) -> Result<(), Self::Error> {
        parser.set_newline_as_trivia(false);
        parser.bump_expected(SyntaxKind::TypeKw);

        parser.set_scope_recovery_stack(&[SyntaxKind::Ident, SyntaxKind::Eq]);
        parser.find_and_pop_name(SyntaxKind::TraitTypeItem)?;

        if parser.current_kind() == Some(SyntaxKind::Colon) {
            parser.parse(TypeBoundListScope::new(false))?;
        }

        if parser.current_kind() == Some(SyntaxKind::Eq) {
            parser.bump();
            parse_type(parser, None)?;
        }

        Ok(())
    }
}

define_scope! { pub(super) TraitUsesItemScope, TraitUsesItem }
impl super::Parse for TraitUsesItemScope {
    type Error = Recovery<ErrProof>;

    fn parse<S: TokenStream>(&mut self, parser: &mut Parser<S>) -> Result<(), Self::Error> {
        parser.set_newline_as_trivia(false);
        parser.bump_expected(SyntaxKind::UsesKw);
        parser.set_scope_recovery_stack(&[SyntaxKind::Ident, SyntaxKind::Eq]);
        parser.find_and_pop_name(SyntaxKind::TraitUsesItem)?;
        if parser.bump_if(SyntaxKind::Eq) {
            super::func::parse_uses_row(parser)?;
        }
        Ok(())
    }
}

define_scope! { pub(super) TraitShapeItemScope, TraitShapeItem }
impl super::Parse for TraitShapeItemScope {
    type Error = Recovery<ErrProof>;

    fn parse<S: TokenStream>(&mut self, parser: &mut Parser<S>) -> Result<(), Self::Error> {
        parser.set_newline_as_trivia(false);
        // `shape`, a keyword only before the item's name.
        parser.bump_expected(SyntaxKind::Ident);
        parser.set_scope_recovery_stack(&[SyntaxKind::Ident, SyntaxKind::Eq]);
        parser.find_and_pop_name(SyntaxKind::TraitShapeItem)?;
        if parser.bump_if(SyntaxKind::Eq) {
            parse_type(parser, None)?;
        }
        Ok(())
    }
}

define_scope! { TraitConstItemScope, TraitConstItem }
impl super::Parse for TraitConstItemScope {
    type Error = Recovery<ErrProof>;

    fn parse<S: TokenStream>(&mut self, parser: &mut Parser<S>) -> Result<(), Self::Error> {
        parser.set_newline_as_trivia(false);
        parser.bump_expected(SyntaxKind::ConstKw);

        parser.set_scope_recovery_stack(&[SyntaxKind::Ident, SyntaxKind::Colon, SyntaxKind::Eq]);

        parser.find_and_pop_name(SyntaxKind::TraitConstItem)?;

        if parser.find_and_pop(
            SyntaxKind::Colon,
            ExpectedKind::TypeSpecifier(SyntaxKind::TraitConstItem),
        )? {
            parser.bump();
            parse_type(parser, None)?;
        }

        parser.set_newline_as_trivia(true);
        if parser.bump_if(SyntaxKind::Eq) {
            parse_expr(parser)?;
        }
        Ok(())
    }
}

define_scope! { ImplScope { is_unsafe: bool }, Impl, (ForKw, LBrace) }
impl super::Parse for ImplScope {
    type Error = Recovery<ErrProof>;

    fn parse<S: TokenStream>(&mut self, parser: &mut Parser<S>) -> Result<(), Self::Error> {
        parser.bump_expected(SyntaxKind::ImplKw);

        parse_generic_params_opt(parser)?;

        let is_impl_trait = parser.dry_run(|parser| {
            parser.parse(TraitRefScope::default()).is_ok()
                && parser
                    .find(SyntaxKind::ForKw, ExpectedKind::Unspecified)
                    .is_ok_and(|x| x)
        });

        if is_impl_trait {
            parser.set_scope_kind(SyntaxKind::ImplTrait);
            parser.set_scope_recovery_stack(&[
                SyntaxKind::ForKw,
                SyntaxKind::WhereKw,
                SyntaxKind::LBrace,
            ]);

            parser.parse_or_recover(TraitRefScope::default())?;
            if parser.find_and_pop(SyntaxKind::ForKw, ExpectedKind::Unspecified)? {
                parser.bump();
            }
        } else {
            if self.is_unsafe {
                parser.error("an inherent `impl` cannot be `unsafe`; only a trait's can");
            }
            parser.set_scope_recovery_stack(&[SyntaxKind::WhereKw, SyntaxKind::LBrace]);
        }

        parse_type(parser, None)?;

        let mut has_provider = is_impl_trait && starts_with_provider(parser);
        if has_provider {
            parser.parse(WithProviderScope::default())?;
            parser.pop_recovery_stack();
        } else {
            parser.expect_and_pop_recovery_stack()?;
        }
        parse_where_clause_opt(
            parser,
            if has_provider {
                ItemBlock::Absent
            } else {
                ItemBlock::Required
            },
        )?;

        if is_impl_trait && !has_provider && starts_with_provider(parser) {
            parser.parse(WithProviderScope::default())?;
            has_provider = true;
        }

        if has_provider {
            // Bodyless derive request: trailing `{ ... }` is a parse error.
            let newline_as_trivia = parser.set_newline_as_trivia(false);
            let has_trailing_brace = parser.current_kind() == Some(SyntaxKind::LBrace);
            parser.set_newline_as_trivia(newline_as_trivia);
            if has_trailing_brace {
                parser.error("derived `impl` cannot have a body `{ ... }`");
                parser.parse(ImplTraitItemListScope::default())?;
            }
            return Ok(());
        }

        if parser.find_and_pop(
            SyntaxKind::LBrace,
            ExpectedKind::Body(SyntaxKind::ImplTrait),
        )? {
            if is_impl_trait {
                parser.parse(ImplTraitItemListScope::default())?;
            } else {
                parser.parse(ImplItemListScope::default())?;
            }
        }
        Ok(())
    }
}

pub(super) fn starts_with_provider<S: TokenStream>(parser: &mut Parser<S>) -> bool {
    let newline_as_trivia = parser.set_newline_as_trivia(true);
    let is_with_lparen = parser.current_token().is_some_and(|t| t.text() == "with")
        && matches!(
            parser.peek_n_non_trivia(2).as_slice(),
            [SyntaxKind::Ident, SyntaxKind::LParen]
        );
    parser.set_newline_as_trivia(newline_as_trivia);
    is_with_lparen
}

define_scope! { WithProviderScope, WithProvider, (RParen) }
impl super::Parse for WithProviderScope {
    type Error = Recovery<ErrProof>;

    fn parse<S: TokenStream>(&mut self, parser: &mut Parser<S>) -> Result<(), Self::Error> {
        parser.bump_expected(SyntaxKind::Ident);
        parser.bump_expected(SyntaxKind::LParen);
        let newline_as_trivia = parser.set_newline_as_trivia(true);
        let res = parse_type(parser, None);
        parser.set_newline_as_trivia(newline_as_trivia);
        res?;
        if parser.current_kind() == Some(SyntaxKind::RParen) {
            parser.bump();
        } else {
            parser.error("expected `)` after provider path");
        }
        Ok(())
    }
}

define_scope! { ImplTraitItemListScope, TraitItemList, (RBrace, UnsafeKw, FnKw, TypeKw, ConstKw, UsesKw) }
impl super::Parse for ImplTraitItemListScope {
    type Error = Recovery<ErrProof>;

    fn parse<S: TokenStream>(&mut self, parser: &mut Parser<S>) -> Result<(), Self::Error> {
        parse_trait_item_block(parser, FuncDefScope::Impl)
    }
}

define_scope! { ImplItemListScope, ImplItemList, (RBrace, ConstKw, FnKw) }
impl super::Parse for ImplItemListScope {
    type Error = Recovery<ErrProof>;

    fn parse<S: TokenStream>(&mut self, parser: &mut Parser<S>) -> Result<(), Self::Error> {
        parse_fn_item_block(parser, FuncDefScope::Impl, true)
    }
}

define_scope! { pub(super) UseScope, Use }
impl super::Parse for UseScope {
    type Error = Recovery<ErrProof>;

    fn parse<S: TokenStream>(&mut self, parser: &mut Parser<S>) -> Result<(), Self::Error> {
        parser.bump_expected(SyntaxKind::UseKw);
        parser.parse(UseTreeScope::default())
    }
}

define_scope! { ConstScope, Const }
impl super::Parse for ConstScope {
    type Error = Recovery<ErrProof>;

    fn parse<S: TokenStream>(&mut self, parser: &mut Parser<S>) -> Result<(), Self::Error> {
        parse_attr_list(parser)?;

        parser.bump_expected(SyntaxKind::ConstKw);
        parser.set_newline_as_trivia(false);
        parser.set_scope_recovery_stack(&[SyntaxKind::Ident, SyntaxKind::Colon, SyntaxKind::Eq]);

        parser.find_and_pop_name(SyntaxKind::Const)?;
        if parser.find_and_pop(
            SyntaxKind::Colon,
            ExpectedKind::TypeSpecifier(SyntaxKind::Const),
        )? {
            parser.bump();
            parse_type(parser, None)?;
        }

        parser.set_newline_as_trivia(true);
        if parser.current_kind() == Some(SyntaxKind::UsesKw) {
            parser.parse(super::func::UsesClauseScope::default())?;
        }
        if parser.find_and_pop(SyntaxKind::Eq, ExpectedKind::Unspecified)? {
            parser.bump();
            parse_expr(parser)?;
        }
        Ok(())
    }
}

define_scope! { StaticAssertScope, StaticAssert }
impl super::Parse for StaticAssertScope {
    type Error = Recovery<ErrProof>;

    fn parse<S: TokenStream>(&mut self, parser: &mut Parser<S>) -> Result<(), Self::Error> {
        parser.bump_expected(SyntaxKind::StaticAssertKw);
        parser.set_newline_as_trivia(true);
        parser.set_scope_recovery_stack(&[SyntaxKind::LParen, SyntaxKind::RParen]);

        if parser.find_and_pop(
            SyntaxKind::LParen,
            ExpectedKind::Syntax(SyntaxKind::StaticAssert),
        )? {
            parser.bump();
            if parser.current_kind() != Some(SyntaxKind::RParen) {
                parse_expr(parser)?;
            }
        }

        if parser.find_and_pop(
            SyntaxKind::RParen,
            ExpectedKind::ClosingBracket {
                bracket: SyntaxKind::RParen,
                parent: SyntaxKind::StaticAssert,
            },
        )? {
            parser.bump();
        }
        Ok(())
    }
}

define_scope! { ExternScope, Extern }
impl super::Parse for ExternScope {
    type Error = Recovery<ErrProof>;

    fn parse<S: TokenStream>(&mut self, parser: &mut Parser<S>) -> Result<(), Self::Error> {
        parser.bump_expected(SyntaxKind::ExternKw);

        parser.set_scope_recovery_stack(&[SyntaxKind::LBrace]);
        if parser.find(SyntaxKind::LBrace, ExpectedKind::Body(SyntaxKind::Extern))? {
            parser.parse(ExternItemListScope::default())?;
        }
        Ok(())
    }
}

define_scope! { ExternItemListScope, ExternItemList, (PubKw, UnsafeKw, ConstKw, FnKw) }
impl super::Parse for ExternItemListScope {
    type Error = Recovery<ErrProof>;

    fn parse<S: TokenStream>(&mut self, parser: &mut Parser<S>) -> Result<(), Self::Error> {
        parse_fn_item_block(parser, FuncDefScope::Extern, false)
    }
}

define_scope! { TypeAliasScope, TypeAlias }
impl super::Parse for TypeAliasScope {
    type Error = Recovery<ErrProof>;

    fn parse<S: TokenStream>(&mut self, parser: &mut Parser<S>) -> Result<(), Self::Error> {
        parser.set_newline_as_trivia(false);
        parser.bump_expected(SyntaxKind::TypeKw);

        parser.set_scope_recovery_stack(&[SyntaxKind::Ident, SyntaxKind::Lt, SyntaxKind::Eq]);
        parser.find_and_pop_name(SyntaxKind::TypeAlias)?;

        parser.pop_recovery_stack();
        parse_generic_params_opt(parser)?;

        if parser.find_and_pop(SyntaxKind::Eq, ExpectedKind::Unspecified)? {
            parser.bump();
            parse_type(parser, None)?;
        }
        Ok(())
    }
}

/// This function is used to parse items in `impl` and `extern` blocks,
/// which only allow `fn` definitions (and, in `impl` blocks, associated
/// `const` items).
fn parse_fn_item_block<S: TokenStream>(
    parser: &mut Parser<S>,
    fn_def_scope: FuncDefScope,
    allow_consts: bool,
) -> Result<(), Recovery<ErrProof>> {
    parser.bump_expected(SyntaxKind::LBrace);
    loop {
        parser.set_newline_as_trivia(true);
        if matches!(parser.current_kind(), Some(SyntaxKind::RBrace) | None) {
            break;
        }

        if parser.at_quote_hole() {
            parser.parse(super::expr_atom::QuoteHoleScope::new(true))?;
            continue;
        }

        let mut checkpoint = attr::parse_attr_list(parser)?;
        let modifiers = parse_item_modifiers(parser, &mut checkpoint);

        let is_fn_head = is_fn_item_head(parser);

        if modifiers.is_unsafe && !is_fn_head {
            parser.error("expected `fn` after `unsafe` keyword");
        }

        if is_fn_head {
            parser.parse_cp(FuncScope::new(fn_def_scope), checkpoint)?;
        } else if allow_consts && parser.current_kind() == Some(SyntaxKind::ConstKw) {
            parser.parse_cp(TraitConstItemScope::default(), checkpoint)?;
        } else {
            let proof = if allow_consts {
                parser.error("only `fn` or `const` is allowed in this block")
            } else {
                parser.error("only `fn` is allowed in this block")
            };
            if parser.current_kind() == Some(SyntaxKind::ConstKw) {
                parser.bump();
            }
            parser.try_recover().map_err(|r| r.add_err_proof(proof))?;
        }
    }

    parser.bump_or_recover(SyntaxKind::RBrace, "expected `}` to close the block")
}

fn parse_trait_item_block<S: TokenStream>(
    parser: &mut Parser<S>,
    fn_def_scope: FuncDefScope,
) -> Result<(), Recovery<ErrProof>> {
    parser.bump_expected(SyntaxKind::LBrace);
    loop {
        parser.set_newline_as_trivia(true);
        if matches!(parser.current_kind(), Some(SyntaxKind::RBrace) | None) {
            break;
        }

        if parser.at_quote_hole() {
            parser.parse(super::expr_atom::QuoteHoleScope::new(true))?;
            continue;
        }

        let mut checkpoint = attr::parse_attr_list(parser)?;

        // Trait methods may be `unsafe`; their visibility is the trait's.
        let mut is_unsafe = false;
        while let Some(kind) = parser.current_kind().filter(|k| k.is_modifier_head()) {
            if kind == SyntaxKind::UnsafeKw && !is_unsafe {
                checkpoint.get_or_insert_with(|| parser.checkpoint_after_trivias());
                parser.bump();
                is_unsafe = true;
            } else if kind == SyntaxKind::UnsafeKw {
                parser.unexpected_token_error(format!("duplicate {} modifier", kind.describe()));
            } else {
                parser.unexpected_token_error(format!(
                    "{} modifier is not allowed in this block",
                    kind.describe()
                ));
            }
        }
        if is_unsafe && !is_fn_item_head(parser) {
            parser.error("expected `fn` after `unsafe` keyword");
        }

        match parser.current_kind() {
            Some(SyntaxKind::FnKw) => {
                parser.parse_cp(FuncScope::new(fn_def_scope), checkpoint)?;
            }
            Some(SyntaxKind::TypeKw) => {
                parser.parse_cp(TraitTypeItemScope::default(), checkpoint)?;
            }
            Some(SyntaxKind::ConstKw) if is_fn_item_head(parser) => {
                parser.parse_cp(FuncScope::new(fn_def_scope), checkpoint)?;
            }
            Some(SyntaxKind::ConstKw) => {
                parser.parse_cp(TraitConstItemScope::default(), checkpoint)?;
            }
            Some(SyntaxKind::UsesKw) => {
                parser.parse_cp(TraitUsesItemScope::default(), checkpoint)?;
            }
            Some(SyntaxKind::Ident) if super::expr_atom::at_quoted_shape(parser) => {
                parser.parse_cp(TraitShapeItemScope::default(), checkpoint)?;
            }
            _ => {
                let proof = parser.error_msg_on_current_token(
                    "only `fn`, `type`, `shape`, `const`, or `uses` is allowed in this block",
                );
                parser.try_recover().map_err(|r| r.add_err_proof(proof))?;
            }
        }
    }

    parser.bump_or_recover(SyntaxKind::RBrace, "expected `}` to close the block")
}
