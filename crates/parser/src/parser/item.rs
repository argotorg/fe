use super::{
    Checkpoint, ErrProof, Parser, Recovery,
    attr::{self, parse_attr_list, parse_inner_attr_list},
    define_scope,
    expr::parse_expr,
    expr_atom::BlockExprScope,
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
    pub ItemListScope {inside_mod: bool, seen_with: bool},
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
            // A module has one `with` declaration. It is found before the item
            // is parsed, so that the second one is reported at its own start.
            let is_with = parser.dry_run(|parser| {
                let _ = attr::parse_attr_list(parser);
                while matches!(parser.current_kind(), Some(PubKw | UnsafeKw)) {
                    parser.bump();
                }
                is_with_declaration_head(parser)
            });
            if is_with && self.seen_with {
                parser.error_msg_on_current_token(
                    "a module has one `with` declaration; list every implementation in it",
                );
            }
            self.seen_with |= is_with;
            let ok = parser.parse_ok(ItemScope::new(true))?;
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
    pub(super) ItemScope { at_module: bool },
    Item
}
impl super::Parse for ItemScope {
    type Error = Recovery<ErrProof>;

    fn parse<S: TokenStream>(&mut self, parser: &mut Parser<S>) -> Result<(), Self::Error> {
        use crate::SyntaxKind::*;

        let mut checkpoint = attr::parse_attr_list(parser)?;
        let has_attrs = checkpoint.is_some();
        let modifiers = parse_item_modifiers(parser, &mut checkpoint);

        if modifiers.is_unsafe
            && !is_fn_item_head(parser)
            && !matches!(parser.current_kind(), Some(TraitKw | ImplKw))
        {
            parser.error("expected `fn`, `trait` or `impl` after `unsafe` keyword");
        } else if modifiers.is_pub
            && (matches!(parser.current_kind(), Some(ExternKw | StaticAssertKw))
                || parser.is_ident("with"))
        {
            let error_msg = format!(
                "`pub` can't be used for `{}`",
                parser.current_token().unwrap().text()
            );
            parser.error(&error_msg);
        }

        // A module's `with` declaration: `with` is an identifier, so it is
        // recognized by what follows it.
        if is_with_declaration_head(parser) {
            if !self.at_module {
                parser.error("a `with` declaration is written at module level");
            }
            if has_attrs {
                parser.error("a module's `with` declaration takes no attributes");
            }
            return parser
                .parse_cp(WithItemScope::default(), checkpoint)
                .map(|_| ());
        }

        // A quoted `type` is an associated type member; where it is spliced
        // decides whether a type member is allowed there.
        if at_quoted_item_root(parser)
            && !matches!(
                parser.current_kind(),
                Some(FnKw | ConstKw | ImplKw | TypeKw)
            )
            && !(parser.current_kind() == Some(UseKw) && at_quoted_block_root(parser))
        {
            parser.error_msg_on_current_token(
                "only functions, constants, types and impls can be quoted",
            );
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
            Some(ImplKw) => parser.parse_cp(
                ImplScope::new(modifiers.is_unsafe, modifiers.is_pub),
                checkpoint,
            ),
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

/// A quoted function may become a method where it is spliced, so it may take
/// `self`.
/// Only the immediate output items have the bounded Code<Item> whitelist.
/// Bodies of those items contain ordinary Fe declarations, just like authored
/// function bodies; being a descendant of a quote does not change that grammar.
fn at_quoted_item_root<S: TokenStream>(parser: &Parser<S>) -> bool {
    let mut parents = parser.parents.iter().rev().skip(1);
    match parents.next().map(|entry| entry.kind) {
        Some(SyntaxKind::QuoteItemList) => true,
        Some(SyntaxKind::BlockExpr) => parents
            .next()
            .is_some_and(|entry| entry.kind == SyntaxKind::QuoteExpr),
        _ => false,
    }
}

/// Whether the item starts the block of a quoted expression, where an import
/// declares names for the statements that follow, as in a function body.
fn at_quoted_block_root<S: TokenStream>(parser: &Parser<S>) -> bool {
    let mut parents = parser.parents.iter().rev().skip(1);
    parents.next().map(|entry| entry.kind) == Some(SyntaxKind::BlockExpr)
        && parents
            .next()
            .is_some_and(|entry| entry.kind == SyntaxKind::QuoteExpr)
}

fn quoted_fn_scope<S: TokenStream>(parser: &Parser<S>) -> FuncDefScope {
    if at_quoted_item_root(parser) {
        FuncDefScope::Impl
    } else {
        FuncDefScope::Normal
    }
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

/// The head of a module's `with` declaration: the identifier `with` and a
/// parenthesized list. `with` is not a keyword, so an item is recognized as
/// this declaration by the `(` after it.
fn is_with_declaration_head<S: TokenStream>(parser: &mut Parser<S>) -> bool {
    parser.is_ident("with")
        && matches!(
            parser.peek_n_non_trivia(2).as_slice(),
            [SyntaxKind::Ident, SyntaxKind::LParen]
        )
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

        if parser.find_and_pop(SyntaxKind::Ident, ExpectedKind::Name(SyntaxKind::Mod))? {
            parser.bump();
        }
        if parser.find_and_pop(SyntaxKind::LBrace, ExpectedKind::Body(SyntaxKind::Mod))? {
            parser.parse(ItemListScope::new(true, false))?;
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

        if parser.find_and_pop(SyntaxKind::Ident, ExpectedKind::Name(SyntaxKind::Contract))? {
            parser.bump();
        }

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

            parser.parse(RecordFieldDefScope::new(false))?;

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

define_scope! { RecvArmListScope, RecvArmList }
impl super::Parse for RecvArmListScope {
    type Error = Recovery<ErrProof>;

    fn parse<S: TokenStream>(&mut self, parser: &mut Parser<S>) -> Result<(), Self::Error> {
        parser.bump_expected(SyntaxKind::LBrace);
        while parser.current_kind() != Some(SyntaxKind::RBrace) && parser.current_kind().is_some() {
            parser.parse(RecvArmScope::default())?;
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

        if parser.find_and_pop(SyntaxKind::Ident, ExpectedKind::Name(SyntaxKind::Msg))? {
            parser.bump();
        }
        if parser.find_and_pop(SyntaxKind::LBrace, ExpectedKind::Body(SyntaxKind::Msg))? {
            parser.parse(MsgVariantListScope::default())?;
        }
        Ok(())
    }
}

define_scope! { MsgVariantListScope, MsgVariantList, (Comma, RBrace) }
impl super::Parse for MsgVariantListScope {
    type Error = Recovery<ErrProof>;

    fn parse<S: TokenStream>(&mut self, parser: &mut Parser<S>) -> Result<(), Self::Error> {
        parse_list(
            parser,
            true,
            SyntaxKind::MsgVariantList,
            (SyntaxKind::LBrace, SyntaxKind::RBrace),
            |parser| parser.parse(MsgVariantScope::default()),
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
        parser.bump_or_recover(SyntaxKind::Ident, "expected identifier for message variant")?;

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
            |parser| parser.parse(RecordFieldDefScope::new(false)),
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

        if parser.find_and_pop(SyntaxKind::Ident, ExpectedKind::Name(SyntaxKind::Enum))? {
            parser.bump();
        }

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

define_scope! { VariantDefListScope, VariantDefList, (Comma, RBrace) }
impl super::Parse for VariantDefListScope {
    type Error = Recovery<ErrProof>;

    fn parse<S: TokenStream>(&mut self, parser: &mut Parser<S>) -> Result<(), Self::Error> {
        parse_list(
            parser,
            true,
            SyntaxKind::VariantDefList,
            (SyntaxKind::LBrace, SyntaxKind::RBrace),
            |parser| parser.parse(VariantDefScope::default()),
        )
    }
}

define_scope! { VariantDefScope, VariantDef }
impl super::Parse for VariantDefScope {
    type Error = Recovery<ErrProof>;
    fn parse<S: TokenStream>(&mut self, parser: &mut Parser<S>) -> Result<(), Self::Error> {
        parse_attr_list(parser)?;
        parser.bump_or_recover(SyntaxKind::Ident, "expected ident for the variant name")?;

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
        if parser.find_and_pop(SyntaxKind::Ident, ExpectedKind::Name(SyntaxKind::Trait))? {
            parser.bump();
        }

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

define_scope! { TraitTypeItemScope, TraitTypeItem }
impl super::Parse for TraitTypeItemScope {
    type Error = Recovery<ErrProof>;

    fn parse<S: TokenStream>(&mut self, parser: &mut Parser<S>) -> Result<(), Self::Error> {
        parser.set_newline_as_trivia(false);
        parser.bump_expected(SyntaxKind::TypeKw);

        parser.set_scope_recovery_stack(&[SyntaxKind::Ident, SyntaxKind::Eq]);
        if parser.find_and_pop(
            SyntaxKind::Ident,
            ExpectedKind::Name(SyntaxKind::TraitTypeItem),
        )? {
            parser.bump();
        }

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

define_scope! { TraitUsesItemScope, TraitUsesItem }
impl super::Parse for TraitUsesItemScope {
    type Error = Recovery<ErrProof>;

    fn parse<S: TokenStream>(&mut self, parser: &mut Parser<S>) -> Result<(), Self::Error> {
        parser.set_newline_as_trivia(false);
        parser.bump_expected(SyntaxKind::UsesKw);
        parser.set_scope_recovery_stack(&[SyntaxKind::Ident, SyntaxKind::Eq]);
        if parser.find_and_pop(
            SyntaxKind::Ident,
            ExpectedKind::Name(SyntaxKind::TraitUsesItem),
        )? {
            parser.bump();
        }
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
        if parser.find_and_pop(
            SyntaxKind::Ident,
            ExpectedKind::Name(SyntaxKind::TraitShapeItem),
        )? {
            parser.bump();
        }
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

        if parser.at_quote_hole() {
            parser.pop_recovery_stack();
            parser.parse(super::expr_atom::QuoteHoleScope::default())?;
        } else if parser.find_and_pop(
            SyntaxKind::Ident,
            ExpectedKind::Name(SyntaxKind::TraitConstItem),
        )? {
            parser.bump();
        }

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

define_scope! { ImplScope { is_unsafe: bool, is_pub: bool }, Impl, (ForKw, LBrace) }
impl super::Parse for ImplScope {
    type Error = Recovery<ErrProof>;

    fn parse<S: TokenStream>(&mut self, parser: &mut Parser<S>) -> Result<(), Self::Error> {
        parser.bump_expected(SyntaxKind::ImplKw);

        parse_generic_params_opt(parser)?;

        let is_impl_trait = parser.dry_run(|parser| {
            if parser.parse(TraitRefScope::default()).is_err() {
                return false;
            }
            if parser.current_kind() == Some(SyntaxKind::ForKw) {
                return true;
            }
            if parser.recovery_mode == super::RecoveryMode::NoRecover {
                return false;
            }
            parser.set_newline_as_trivia(false);
            while let Some(kind) = parser.current_kind() {
                if kind == SyntaxKind::Newline
                    || kind == SyntaxKind::WhereKw
                    || kind == SyntaxKind::AsKw
                    || parser.is_ident("with")
                {
                    return false;
                }
                if kind == SyntaxKind::ForKw {
                    return true;
                }
                if parser
                    .parents
                    .iter()
                    .any(|scope| scope.is_recovery_match(kind))
                {
                    return false;
                }
                parser.bump();
            }
            false
        });
        parser.set_newline_as_trivia(true);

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

        // A malformed selection name is reported without losing the impl body.
        // `pub` makes an implementation's name visible as an item's is;
        // an unnamed implementation has no name to publish.
        if self.is_pub && parser.current_kind() != Some(SyntaxKind::AsKw) {
            parser.error("`pub` can be used for an `impl` only when it names the implementation (`impl Trait for Type as Name`)");
        }
        if parser.bump_if(SyntaxKind::AsKw) {
            if !is_impl_trait {
                parser.error("only trait impls can be named");
            }
            // `with` is an identifier to the lexer. Followed by `(` it opens the
            // provider header, so the name is missing; it is not taken as the name.
            let header_follows = parser.is_ident("with")
                && parser.peek_n_non_trivia(2).get(1) == Some(&SyntaxKind::LParen);
            if !header_follows && parser.bump_if(SyntaxKind::Ident) {
                if matches!(
                    parser.current_kind(),
                    Some(SyntaxKind::Colon2 | SyntaxKind::Lt)
                ) {
                    parser.error("an impl name is a single identifier");
                    // The rest of the written path is part of this report,
                    // not an unexpected token of the impl header.
                    let _ = parser.parse(ImplNameTailScope::default());
                }
            } else {
                parser.error("expected a name for the impl after `as`");
            }
        }

        if parser
            .current_token()
            .is_some_and(|token| token.text() == "with")
        {
            let parent = if is_impl_trait {
                SyntaxKind::ImplTrait
            } else {
                SyntaxKind::Impl
            };
            parser.bump();
            parser.set_scope_recovery_stack(&[SyntaxKind::LParen, SyntaxKind::RParen]);
            parser.set_newline_as_trivia(true);
            if parser.find_and_pop(SyntaxKind::LParen, ExpectedKind::Unspecified)? {
                parser.bump();
                parser.parse_or_recover(PathScope::default())?;
            }
            if parser.find_and_pop(
                SyntaxKind::RParen,
                ExpectedKind::ClosingBracket {
                    bracket: SyntaxKind::RParen,
                    parent,
                },
            )? {
                parser.bump();
            }
            // A provider header has no body; its requirements follow the provider.
            parse_where_clause_opt(parser, ItemBlock::Absent)?;
            return Ok(());
        }
        parser.expect_and_pop_recovery_stack()?;
        parse_where_clause_opt(parser, ItemBlock::Required)?;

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

// What follows the identifier of a malformed impl name: the remaining `::`
// segments and generic arguments of a path.
define_scope! { ImplNameTailScope, Error }
impl super::Parse for ImplNameTailScope {
    type Error = Recovery<ErrProof>;

    fn parse<S: TokenStream>(&mut self, parser: &mut Parser<S>) -> Result<(), Self::Error> {
        // Inside generic arguments, a braced expression is part of them.
        let (mut angles, mut braces) = (0usize, 0usize);
        while let Some(kind) = parser.current_kind() {
            let consumed = match kind {
                SyntaxKind::Colon2 | SyntaxKind::Ident => true,
                SyntaxKind::Lt => {
                    angles += 1;
                    true
                }
                _ if angles == 0 => false,
                SyntaxKind::Gt if braces == 0 => {
                    angles -= 1;
                    true
                }
                SyntaxKind::LBrace => {
                    braces += 1;
                    true
                }
                SyntaxKind::RBrace if braces > 0 => {
                    braces -= 1;
                    true
                }
                // Only what starts the next item or ends the block can end
                // an unclosed list.
                SyntaxKind::RBrace
                | SyntaxKind::FnKw
                | SyntaxKind::StructKw
                | SyntaxKind::EnumKw
                | SyntaxKind::TraitKw
                | SyntaxKind::ImplKw
                | SyntaxKind::ContractKw
                | SyntaxKind::ModKw
                | SyntaxKind::UseKw
                | SyntaxKind::PubKw => false,
                _ => true,
            };
            if !consumed {
                break;
            }
            parser.bump();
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

        if parser.at_quote_hole() {
            parser.pop_recovery_stack();
            parser.parse(super::expr_atom::QuoteHoleScope::default())?;
        } else if parser.find_and_pop(SyntaxKind::Ident, ExpectedKind::Name(SyntaxKind::Const))? {
            parser.bump();
        }
        if parser.find_and_pop(
            SyntaxKind::Colon,
            ExpectedKind::TypeSpecifier(SyntaxKind::Const),
        )? {
            parser.bump();
            parse_type(parser, None)?;
        }

        parser.set_newline_as_trivia(true);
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

define_scope! { WithItemScope, WithItem }
impl super::Parse for WithItemScope {
    type Error = Recovery<ErrProof>;

    fn parse<S: TokenStream>(&mut self, parser: &mut Parser<S>) -> Result<(), Self::Error> {
        parser.bump_expected(SyntaxKind::Ident); // `with`
        parser.parse(WithItemListScope::default())?;
        parser.set_newline_as_trivia(false);
        if parser.current_kind() == Some(SyntaxKind::LBrace) {
            parser.error_msg_on_current_token(
                "a module's `with` declaration has no block; it applies to every item of the module",
            );
        }
        Ok(())
    }
}

define_scope! { WithItemListScope, WithItemList, (RParen, Comma) }
impl super::Parse for WithItemListScope {
    type Error = Recovery<ErrProof>;

    fn parse<S: TokenStream>(&mut self, parser: &mut Parser<S>) -> Result<(), Self::Error> {
        if parser.peek_n_non_trivia(2).as_slice() == [SyntaxKind::LParen, SyntaxKind::RParen] {
            parser.error("a module's `with` declaration needs at least one operand");
        }
        parse_list(
            parser,
            false,
            SyntaxKind::WithItemList,
            (SyntaxKind::LParen, SyntaxKind::RParen),
            |parser| parser.parse(WithItemOperandScope::default()),
        )
    }
}

define_scope! { WithItemOperandScope, WithParam }
impl super::Parse for WithItemOperandScope {
    type Error = Recovery<ErrProof>;

    fn parse<S: TokenStream>(&mut self, parser: &mut Parser<S>) -> Result<(), Self::Error> {
        const OPERAND: &str = "a module's `with` names implementations (`Name`, `path::Name`, `Name<Args>` or `<Type as Trait>`) or supplies a value (`Key = value`)";
        if !parser
            .current_kind()
            .is_some_and(super::path::is_path_segment)
        {
            parser.error_msg_on_current_token(OPERAND);
            return Ok(());
        }
        parser.parse_or_recover(PathScope::default())?;
        if parser.bump_if(SyntaxKind::Eq) {
            return parse_expr(parser);
        }
        if !matches!(
            parser.current_kind(),
            Some(SyntaxKind::Comma | SyntaxKind::RParen)
        ) {
            parser.error_msg_on_current_token(OPERAND);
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
        if parser.find_and_pop(SyntaxKind::Ident, ExpectedKind::Name(SyntaxKind::TypeAlias))? {
            parser.bump();
        }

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
            parser.parse(super::expr_atom::QuoteHoleScope::default())?;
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
            parser.parse(super::expr_atom::QuoteHoleScope::default())?;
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
            Some(SyntaxKind::Ident)
                if parser.is_ident("shape")
                    && parser.peek_n_non_trivia(2).as_slice()
                        == [SyntaxKind::Ident, SyntaxKind::Ident] =>
            {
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
