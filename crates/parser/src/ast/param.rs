use rowan::ast::AstNode;

use super::{ast_node, support};
use crate::{FeLang, SyntaxKind as SK, SyntaxToken, ast::Type};

ast_node! {
    /// A list of parameters.
    /// `(self, a: u256, b: u256)`
    pub struct FuncParamList,
    SK::FuncParamList,
    IntoIterator<Item=FuncParam>,
}

impl FuncParamList {
    pub fn elements(&self) -> impl Iterator<Item = super::DeclListElement<FuncParam>> {
        self.syntax()
            .children()
            .filter_map(super::DeclListElement::cast)
    }

    /// Whether this list is the body of a `quote params` expression.
    pub fn is_braced(&self) -> bool {
        support::token(self.syntax(), SK::LBrace).is_some()
    }
}

ast_node! {
    /// A single parameter.
    /// `self`
    /// `a: u256`
    /// `_ a: u256`
    /// `_ (a, b): (u256, u256)`
    pub struct FuncParam,
    SK::FnParam,
}
impl FuncParam {
    /// A name splice in this slot inside a quotation.
    pub fn name_hole(&self) -> Option<super::QuoteHole> {
        support::child(self.syntax())
    }

    /// Returns the `ref` keyword for shorthand borrowed receivers (`ref self`).
    pub fn ref_token(&self) -> Option<SyntaxToken> {
        support::token(self.syntax(), SK::RefKw)
    }

    /// Returns the `own` keyword for shorthand owned receivers (`own self`).
    pub fn own_token(&self) -> Option<SyntaxToken> {
        support::token(self.syntax(), SK::OwnKw)
    }

    /// Returns the `mut` keyword if the parameter is mutable.
    pub fn mut_token(&self) -> Option<SyntaxToken> {
        support::token(self.syntax(), SK::MutKw)
    }

    /// Returns the `mut?` keyword for the shorthand receiver at the item's
    /// mode (`mut? self`).
    pub fn maybe_mut_token(&self) -> Option<SyntaxToken> {
        support::token(self.syntax(), SK::MaybeMutKw)
    }

    /// Returns the `var` keyword of a mutable owned parameter.
    pub fn var_token(&self) -> Option<SyntaxToken> {
        support::token(self.syntax(), SK::VarKw)
    }

    /// Returns `true` if the parameter uses `_` as an argument label (e.g.
    /// `_ x: u256`), meaning it doesn't have an argument label at the call site.
    pub fn is_label_suppressed(&self) -> bool {
        let mut param_names = self.syntax().children_with_tokens().filter_map(|child| {
            if let rowan::NodeOrToken::Token(token) = child {
                FuncParamName::from_token(token)
            } else {
                None
            }
        });

        match (param_names.next(), param_names.next()) {
            (Some(FuncParamName::Underscore(_)), Some(_)) => true,
            (Some(FuncParamName::Underscore(_)), None) => {
                self.pat().is_some() || self.name_hole().is_some()
            }
            _ => false,
        }
    }

    /// Returns the `..` of a spread parameter, `..A`.
    pub fn spread_token(&self) -> Option<SyntaxToken> {
        support::token(self.syntax(), SK::Dot2)
    }

    /// Returns the `...` that stands for a C variadic function's extra
    /// arguments, a parameter of its own.
    pub fn variadic_token(&self) -> Option<SyntaxToken> {
        support::token(self.syntax(), SK::Dot3)
    }

    /// Returns the pattern a parameter destructures with instead of a name.
    /// `(a, b)` in `_ (a, b): (u256, u256)`.
    pub fn pat(&self) -> Option<super::Pat> {
        support::child(self.syntax())
    }

    /// Returns the name of the parameter.
    /// `a` in `_ a: u256`.
    pub fn name(&self) -> Option<FuncParamName> {
        if self.pat().is_some() || self.name_hole().is_some() {
            return None;
        }
        let mut param_names = self.syntax().children_with_tokens().filter_map(|child| {
            if let rowan::NodeOrToken::Token(token) = child {
                FuncParamName::from_token(token)
            } else {
                None
            }
        });

        let first = param_names.next()?;
        let second = param_names.next();

        // If the label is `_`, the following name token is the parameter name.
        // Otherwise, the first token is both the label and the name.
        match (first, second) {
            (FuncParamName::Underscore(_), Some(second)) => Some(second),
            (first, _) => Some(first),
        }
    }

    /// Returns the type of the parameter.
    /// `u256` in `a: u256`.
    pub fn ty(&self) -> Option<super::Type> {
        support::child(self.syntax())
    }
}

ast_node! {
    /// A list of generic parameters.
    /// `<T: Trait, U>`
    pub struct GenericParamList,
    SK::GenericParamList,
    IntoIterator<Item=GenericParam>,

}

ast_node! {
    /// A generic parameter.
    /// `T`
    /// `T: Trait`
    /// `const N: usize`
    /// `shape A`
    /// `kind K`
    pub struct GenericParam,
    SK::TypeGenericParam | SK::ConstGenericParam | SK::ShapeGenericParam | SK::KindGenericParam,
}
impl GenericParam {
    /// Returns the specific kind of the generic parameter.
    pub fn kind(&self) -> GenericParamKind {
        match self.syntax().kind() {
            SK::TypeGenericParam => {
                GenericParamKind::Type(AstNode::cast(self.syntax().clone()).unwrap())
            }
            SK::ConstGenericParam => {
                GenericParamKind::Const(AstNode::cast(self.syntax().clone()).unwrap())
            }
            SK::ShapeGenericParam => {
                GenericParamKind::Shape(AstNode::cast(self.syntax().clone()).unwrap())
            }
            SK::KindGenericParam => {
                GenericParamKind::Kind(AstNode::cast(self.syntax().clone()).unwrap())
            }
            _ => unreachable!(),
        }
    }
}

/// A generic parameter kind.
/// `Type` is either `T` or `T: Trait`.
/// `Const` is `const N: usize`.
/// `Shape` is `shape A`.
/// `Kind` is `kind K`.
#[derive(Debug, Clone, PartialEq, Eq, Hash, derive_more::From, derive_more::TryInto)]
pub enum GenericParamKind {
    Type(TypeGenericParam),
    Const(ConstGenericParam),
    Shape(ShapeGenericParam),
    Kind(KindGenericParam),
}

impl GenericParamKind {
    pub fn syntax(&self) -> &rowan::SyntaxNode<FeLang> {
        match self {
            GenericParamKind::Type(param) => param.syntax(),
            GenericParamKind::Const(param) => param.syntax(),
            GenericParamKind::Shape(param) => param.syntax(),
            GenericParamKind::Kind(param) => param.syntax(),
        }
    }
}

ast_node! {
    /// `(label1: arg1, arg2, ..)`
    pub struct CallArgList,
    SK::CallArgList,
    IntoIterator<Item=CallArg>,
}

ast_node! {
    /// `label1: arg1`
    pub struct CallArg,
    SK::CallArg,
}
impl CallArg {
    /// A name splice in this slot inside a quotation.
    pub fn label_hole(&self) -> Option<super::QuoteHole> {
        support::child(self.syntax())
    }

    /// Returns the label of the argument.
    /// `label1` in `label1: arg1`.
    pub fn label(&self) -> Option<SyntaxToken> {
        support::token(self.syntax(), SK::Ident)
    }

    /// Returns the expression of the argument.
    /// `arg1` in `label1: arg1`.
    pub fn expr(&self) -> Option<super::Expr> {
        support::child(self.syntax())
    }
}

ast_node! {
    /// A type generic parameter.
    /// `T`
    /// `T: Trait`
    pub struct TypeGenericParam,
    SK::TypeGenericParam,
}
impl TypeGenericParam {
    /// A name splice in this slot inside a quotation.
    pub fn name_hole(&self) -> Option<super::QuoteHole> {
        support::child(self.syntax())
    }

    pub fn name(&self) -> Option<SyntaxToken> {
        support::token(self.syntax(), SK::Ident)
    }

    pub fn bounds(&self) -> Option<TypeBoundList> {
        support::child(self.syntax())
    }

    pub fn default_ty(&self) -> Option<Type> {
        support::child(self.syntax())
    }
}

ast_node! {
    /// A shape generic parameter, `shape A`: a callable's parameter list.
    pub struct ShapeGenericParam,
    SK::ShapeGenericParam,
}
impl ShapeGenericParam {
    /// A name splice in this slot inside a quotation.
    pub fn name_hole(&self) -> Option<super::QuoteHole> {
        support::child(self.syntax())
    }

    /// The parameter's name, after the `shape` keyword.
    pub fn name(&self) -> Option<SyntaxToken> {
        self.syntax()
            .children_with_tokens()
            .filter_map(|element| element.into_token())
            .filter(|token| token.kind() == SK::Ident)
            .nth(1)
    }
}

ast_node! {
    /// A kind generic parameter, `kind K`.
    pub struct KindGenericParam,
    SK::KindGenericParam,
}
impl KindGenericParam {
    /// A name splice in this slot inside a quotation.
    pub fn name_hole(&self) -> Option<super::QuoteHole> {
        support::child(self.syntax())
    }

    /// The parameter's name, after the `kind` keyword.
    pub fn name(&self) -> Option<SyntaxToken> {
        self.syntax()
            .children_with_tokens()
            .filter_map(|element| element.into_token())
            .filter(|token| token.kind() == SK::Ident)
            .nth(1)
    }
}

ast_node! {
    /// A const generic parameter.
    /// `const N: usize`.
    pub struct ConstGenericParam,
    SK::ConstGenericParam,
}
impl ConstGenericParam {
    /// A name splice in this slot inside a quotation.
    pub fn name_hole(&self) -> Option<super::QuoteHole> {
        support::child(self.syntax())
    }

    /// Returns the name of the const generic parameter.
    pub fn name(&self) -> Option<SyntaxToken> {
        support::token(self.syntax(), SK::Ident)
    }

    pub fn const_kw(&self) -> Option<SyntaxToken> {
        support::token(self.syntax(), SK::ConstKw)
    }

    /// Returns the type of the const generic parameter.
    pub fn ty(&self) -> Option<super::Type> {
        support::child(self.syntax())
    }

    pub fn default_expr(&self) -> Option<super::Expr> {
        support::child(self.syntax())
    }
}

ast_node! {
    /// A list of generic arguments.
    /// `<T,
    pub struct GenericArgList,
    SK::GenericArgList,
    IntoIterator<Item=GenericArg>,

}

ast_node! {
    /// A generic argument.
    /// `T`
    /// `T: Trait`
    /// `{expr}`
    /// `lit`
    /// `Output = u64`
    /// `_`
    pub struct GenericArg,
    SK::TypeGenericArg
    | SK::ConstGenericArg
    | SK::AssocTypeGenericArg
    | SK::ModeGenericArg
    | SK::InferGenericArg
    | SK::KindGenericArg,
}
impl GenericArg {
    pub fn kind(&self) -> GenericArgKind {
        match self.syntax().kind() {
            SK::TypeGenericArg => {
                GenericArgKind::Type(AstNode::cast(self.syntax().clone()).unwrap())
            }
            SK::ConstGenericArg => {
                GenericArgKind::Const(AstNode::cast(self.syntax().clone()).unwrap())
            }
            SK::AssocTypeGenericArg => {
                GenericArgKind::AssocType(AstNode::cast(self.syntax().clone()).unwrap())
            }
            SK::ModeGenericArg => {
                GenericArgKind::Mode(AstNode::cast(self.syntax().clone()).unwrap())
            }
            SK::InferGenericArg => {
                GenericArgKind::Infer(AstNode::cast(self.syntax().clone()).unwrap())
            }
            SK::KindGenericArg => {
                GenericArgKind::Kind(AstNode::cast(self.syntax().clone()).unwrap())
            }
            _ => unreachable!(),
        }
    }
}

ast_node! {
    pub struct TypeGenericArg,
    SK::TypeGenericArg,
}
impl TypeGenericArg {
    pub fn ty(&self) -> Option<super::Type> {
        support::child(self.syntax())
    }
}

ast_node! {
    pub struct ConstGenericArg,
    SK::ConstGenericArg,
}
impl ConstGenericArg {
    pub fn expr(&self) -> Option<super::Expr> {
        support::child(self.syntax())
    }
}

ast_node! {
    pub struct AssocTypeGenericArg,
    SK::AssocTypeGenericArg,
}
impl AssocTypeGenericArg {
    /// A name splice in this slot inside a quotation.
    pub fn name_hole(&self) -> Option<super::QuoteHole> {
        support::child(self.syntax())
    }

    pub fn name(&self) -> Option<SyntaxToken> {
        support::token(self.syntax(), SK::Ident)
    }

    /// The `<ref>` or `<mut>` an associated shape is bound at:
    /// `Step<ref> = ref u256`.
    pub fn generic_args(&self) -> Option<GenericArgList> {
        support::child(self.syntax())
    }

    /// The mode the generic arguments name, if they are one mode.
    pub fn mode(&self) -> Option<ModeGenericArg> {
        let mut args = self.generic_args()?.into_iter();
        match (args.next()?.kind(), args.next()) {
            (GenericArgKind::Mode(mode), None) => Some(mode),
            _ => None,
        }
    }

    pub fn ty(&self) -> Option<super::Type> {
        support::child(self.syntax())
    }
}

ast_node! {
    /// `where T: Trait, N > 0`
    pub struct WhereClause,
    SK::WhereClause,
    IntoIterator<Item=WhereClausePredicate>,
}
impl WhereClause {
    pub fn where_kw(&self) -> Option<SyntaxToken> {
        support::token(self.syntax(), SK::WhereKw)
    }
}

ast_node! {
    /// A predicate of a `where` clause: a type bound or a const condition.
    pub struct WhereClausePredicate,
    SK::WherePredicate | SK::WhereConstPredicate | SK::QuoteHole,
}
impl WhereClausePredicate {
    pub fn kind(&self) -> WherePredicateKind {
        match self.syntax().kind() {
            SK::WherePredicate => {
                WherePredicateKind::Type(AstNode::cast(self.syntax().clone()).unwrap())
            }
            SK::WhereConstPredicate => {
                WherePredicateKind::Const(AstNode::cast(self.syntax().clone()).unwrap())
            }
            SK::QuoteHole => {
                WherePredicateKind::Hole(AstNode::cast(self.syntax().clone()).unwrap())
            }
            _ => unreachable!(),
        }
    }
}

pub enum WherePredicateKind {
    /// `T: Trait`
    Type(WherePredicate),
    /// `N > 0`
    Const(WhereConstPredicate),
    /// `${pred}` inside a quotation.
    Hole(super::QuoteHole),
}

ast_node! {
    /// `T: Trait`
    pub struct WherePredicate,
    SK::WherePredicate,
}
impl WherePredicate {
    /// Returns `T` in `T: Trait`.
    pub fn ty(&self) -> Option<super::Type> {
        support::child(self.syntax())
    }

    /// Returns `Trait` in `T: Trait`.
    pub fn bounds(&self) -> Option<TypeBoundList> {
        support::child(self.syntax())
    }
}

ast_node! {
    /// A boolean const expression in a where clause.
    pub struct WhereConstPredicate,
    SK::WhereConstPredicate,
}
impl WhereConstPredicate {
    pub fn expr(&self) -> Option<super::Expr> {
        support::child(self.syntax())
    }
}

// ===== Uses clause AST nodes =====

ast_node! {
    /// `uses Ctx` or `uses (Ctx, mut Storage, c: Ctx, f: mut Foo)`
    pub struct UsesClause,
    SK::UsesClause,
}
impl UsesClause {
    /// The `uses` keyword token.
    pub fn uses_kw(&self) -> Option<SyntaxToken> {
        support::token(self.syntax(), SK::UsesKw)
    }

    /// The parameter list form: `uses ( .. )`.
    pub fn param_list(&self) -> Option<UsesParamList> {
        support::child(self.syntax())
    }

    /// The single-parameter form: `uses Type` or `uses mut Type`.
    pub fn param(&self) -> Option<UsesParam> {
        support::child(self.syntax())
    }
}

ast_node! {
    /// A `uses` parameter list.
    pub struct UsesParamList,
    SK::UsesParamList,
    IntoIterator<Item=UsesParam>,
}

ast_node! {
    /// A single `uses` parameter.
    /// Supports: `Type`, `mut Type`, `mut? Type`, `name: Type`,
    /// `name: mut Type`, `name: mut? Type`.
    pub struct UsesParam,
    SK::UsesParam,
}
impl UsesParam {
    /// A name splice in this slot inside a quotation.
    pub fn name_hole(&self) -> Option<super::QuoteHole> {
        support::child(self.syntax())
    }

    /// Returns the `mut` keyword if present.
    pub fn mut_token(&self) -> Option<SyntaxToken> {
        support::token(self.syntax(), SK::MutKw)
    }

    /// Returns the `mut?` keyword if present: the effect is required at the
    /// item's mode.
    pub fn maybe_mut_token(&self) -> Option<SyntaxToken> {
        support::token(self.syntax(), SK::MaybeMutKw)
    }

    /// Returns the name if present (identifier or underscore).
    pub fn name(&self) -> Option<UsesParamName> {
        let mut param_names = self.syntax().children_with_tokens().filter_map(|child| {
            if let rowan::NodeOrToken::Token(token) = child {
                UsesParamName::from_token(token)
            } else {
                None
            }
        });

        let first = param_names.next();
        match param_names.next() {
            Some(second) => Some(second),
            None => first,
        }
    }

    /// The type key of the uses parameter.
    pub fn ty(&self) -> Option<super::Type> {
        support::child(self.syntax())
    }
}

pub enum UsesParamName {
    /// `name` in `name: Type`
    Ident(SyntaxToken),
    /// `_` in `_ : Type`.
    Underscore(SyntaxToken),
}
impl UsesParamName {
    pub fn syntax(&self) -> SyntaxToken {
        match self {
            UsesParamName::Ident(token) => token,
            UsesParamName::Underscore(token) => token,
        }
        .clone()
    }

    fn from_token(token: SyntaxToken) -> Option<Self> {
        match token.kind() {
            SK::Ident => Some(UsesParamName::Ident(token)),
            SK::Underscore => Some(UsesParamName::Underscore(token)),
            _ => None,
        }
    }
}

/// A generic argument kind.
/// `Type` is either `Type` or `T: Trait`.
/// `Const` is either `{expr}` or `lit`.
/// `AssocType` is `Output = u64`.
/// `Infer` is `_`.
#[derive(Debug, Clone, PartialEq, Eq, Hash, derive_more::From, derive_more::TryInto)]
pub enum GenericArgKind {
    Type(TypeGenericArg),
    Const(ConstGenericArg),
    AssocType(AssocTypeGenericArg),
    Mode(ModeGenericArg),
    Infer(InferGenericArg),
    Kind(KindGenericArg),
}

ast_node! {
    /// `*` or `* -> *`: a kind argument, `Type<* -> *>`.
    pub struct KindGenericArg,
    SK::KindGenericArg,
}
impl KindGenericArg {
    pub fn kind_bound(&self) -> Option<KindBound> {
        support::child(self.syntax())
    }
}

ast_node! {
    /// `ref` or `mut`: the mode an associated shape is named at,
    /// `D::Step<ref>`.
    pub struct ModeGenericArg,
    SK::ModeGenericArg,
}
impl ModeGenericArg {
    /// Whether the mode is `mut`, rather than `ref`.
    pub fn is_mut(&self) -> bool {
        support::token(self.syntax(), SK::MutKw).is_some()
    }
}

ast_node! {
    /// `_`: a generic argument a call infers, `f<_, u8>(x)`.
    pub struct InferGenericArg,
    SK::InferGenericArg,
}

ast_node! {
    /// A type bound list.
    /// `: Trait + Trait2`
    pub struct TypeBoundList,
    SK::TypeBoundList,
    IntoIterator<Item=TypeBound>,
}

ast_node! {
    /// A type bound.
    /// `Trait`
    /// `Trait<T, U>`
    /// `(* -> *) -> *`
    pub struct TypeBound,
    SK::TypeBound,
}
impl TypeBound {
    /// A path of the type bound.
    pub fn trait_bound(&self) -> Option<TraitRef> {
        support::child(self.syntax())
    }

    /// The `?` suppressing a default trait bound, such as `?Droppable`.
    pub fn question_token(&self) -> Option<SyntaxToken> {
        support::token(self.syntax(), SK::Question)
    }

    /// The `mut` or `mut?` before a trait bound: the modes it grants the
    /// trait's `mut?` methods at.
    pub fn mode_token(&self) -> Option<SyntaxToken> {
        support::token(self.syntax(), SK::MutKw)
            .or_else(|| support::token(self.syntax(), SK::MaybeMutKw))
    }

    pub fn kind_bound(&self) -> Option<KindBound> {
        support::child(self.syntax())
    }
}

ast_node! {
    pub struct TraitRef,
    SK::TraitRef
}
impl TraitRef {
    /// A path to the trait.
    pub fn path(&self) -> Option<super::Path> {
        support::child(self.syntax())
    }

    /// The callable shape the trait ref names instead of a path.
    pub fn fn_shape(&self) -> Option<FnShape> {
        support::child(self.syntax())
    }

    /// A generic argument list for the trait.
    pub fn generic_args(&self) -> Option<GenericArgList> {
        support::child(self.syntax())
    }
}

ast_node! {
    /// `Fn(own A, B) -> R`: the callable trait of the
    /// parameter list `(own A, B)`, with the result `R` (or `-> _`, left
    /// open).
    pub struct FnShape,
    SK::FnShape
}
impl FnShape {
    /// `Fn`, `FnMut`, or `FnOnce`.
    pub fn name(&self) -> Option<SyntaxToken> {
        support::token(self.syntax(), SK::Ident)
    }

    /// The parameter types, each with its mode.
    pub fn params(&self) -> Option<super::TupleType> {
        support::child(self.syntax())
    }

    /// The result type after `->`.
    pub fn ret_ty(&self) -> Option<super::Type> {
        self.syntax()
            .children()
            .filter_map(super::Type::cast)
            .nth(1)
    }

    /// Whether the result is `-> _`, left open.
    pub fn infers_ret(&self) -> bool {
        support::token(self.syntax(), SK::Underscore).is_some()
    }
}

ast_node! {
    pub struct KindBound,
     SK::KindBoundAbs | SK::KindBoundMono
}
impl KindBound {
    pub fn mono(&self) -> Option<KindBoundMono> {
        match self.syntax().kind() {
            SK::KindBoundMono => Some(KindBoundMono::cast(self.syntax().clone()).unwrap()),
            _ => None,
        }
    }

    pub fn abs(&self) -> Option<KindBoundAbs> {
        match self.syntax().kind() {
            SK::KindBoundAbs => Some(KindBoundAbs::cast(self.syntax().clone()).unwrap()),
            _ => None,
        }
    }
}

ast_node! {
    pub struct KindBoundMono,
    SK::KindBoundMono,
}

impl KindBoundMono {
    pub fn is_constraint(&self) -> bool {
        support::token(self.syntax(), SK::Ident).is_some_and(|token| token.text() == "Constraint")
    }

    pub fn ident(&self) -> Option<SyntaxToken> {
        support::token(self.syntax(), SK::Ident)
    }
}

ast_node! {
    pub struct KindBoundAbs,
    SK::KindBoundAbs,
}
impl KindBoundAbs {
    pub fn lhs(&self) -> Option<KindBound> {
        support::child(self.syntax())
    }

    pub fn rhs(&self) -> Option<KindBound> {
        support::children(self.syntax()).nth(1)
    }

    pub fn arrow(&self) -> Option<SyntaxToken> {
        support::token(self.syntax(), SK::Arrow)
    }
}

#[derive(Debug, Clone)]
pub enum KindBoundVariant {
    /// `*`
    Mono(KindBoundMono),
    /// `KindBound -> KindBound`
    Abs(KindBoundAbs),
}

/// A trait for AST nodes that can have generic parameters.
pub trait GenericParamsOwner: AstNode<Language = FeLang> {
    /// Returns the generic parameter list of the node.
    fn generic_params(&self) -> Option<GenericParamList> {
        support::child(self.syntax())
    }
}

/// A trait for AST nodes that can have generic arguments.
pub trait GenericArgsOwner: AstNode<Language = FeLang> {
    /// Returns the generic argument list of the node.
    fn generic_args(&self) -> Option<GenericArgList> {
        support::child(self.syntax())
    }
}

/// A trait for AST nodes that can have a where clause.
pub trait WhereClauseOwner: AstNode<Language = FeLang> {
    /// Returns the where clause of the node.
    fn where_clause(&self) -> Option<WhereClause> {
        support::child(self.syntax())
    }
}

pub enum FuncParamName {
    /// `a` in `a: u256`
    Ident(SyntaxToken),
    /// `self` parameter.
    SelfParam(SyntaxToken),
    /// `_` parameter.
    Underscore(SyntaxToken),
}
impl FuncParamName {
    pub fn syntax(&self) -> SyntaxToken {
        match self {
            FuncParamName::Ident(token) => token,
            FuncParamName::SelfParam(token) => token,
            FuncParamName::Underscore(token) => token,
        }
        .clone()
    }

    fn from_token(token: SyntaxToken) -> Option<Self> {
        match token.kind() {
            SK::Ident => Some(FuncParamName::Ident(token)),
            SK::SelfKw => Some(FuncParamName::SelfParam(token)),
            SK::Underscore => Some(FuncParamName::Underscore(token)),
            _ => None,
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::{
        ast::TypeKind,
        lexer::Lexer,
        parser::{
            Parser, RecoveryMode,
            func::FuncScope,
            param::{GenericArgListScope, GenericParamListScope, WhereClauseScope},
        },
    };

    use wasm_bindgen_test::wasm_bindgen_test;

    fn parse_generic_params(source: &str) -> GenericParamList {
        let lexer = Lexer::new(source);
        let mut parser = Parser::new(lexer, RecoveryMode::Recover);
        parser.parse(GenericParamListScope::default()).unwrap();
        GenericParamList::cast(parser.finish_to_node().0).unwrap()
    }

    fn parse_generic_arg(source: &str) -> GenericArgList {
        let lexer = Lexer::new(source);
        let mut parser = Parser::new(lexer, RecoveryMode::Recover);
        parser.parse(GenericArgListScope::default()).unwrap();
        GenericArgList::cast(parser.finish_to_node().0).unwrap()
    }

    fn parse_where_clause(source: &str) -> WhereClause {
        let lexer = Lexer::new(source);
        let mut parser = Parser::new(lexer, RecoveryMode::Recover);
        parser.parse(WhereClauseScope::default()).unwrap();
        WhereClause::cast(parser.finish_to_node().0).unwrap()
    }

    #[test]
    #[wasm_bindgen_test]
    fn trait_family_tokens_distinguish_declarations_and_where_predicates() {
        // The name after `trait` is a trait item in the first and a family in
        // the predicate of the second.
        for (source, traits, families) in [
            (
                "struct S<T> where T: Copy, { value: T }\ntrait Next: Parent {}",
                1,
                0,
            ),
            (
                "struct S<T> where { true }, trait Family: Bound { value: T }",
                0,
                1,
            ),
        ] {
            let (green, errors) = crate::parse_source_file(source, RecoveryMode::NoRecover);
            assert!(errors.is_empty(), "{source}: {errors:?}");
            let root = crate::SyntaxNode::new_root(green);
            let count = |kind| {
                root.descendants()
                    .filter(|node| node.kind() == kind)
                    .count()
            };
            assert_eq!(count(crate::SyntaxKind::Trait), traits, "{source}");
            assert_eq!(
                count(crate::SyntaxKind::TraitFamilyType),
                families,
                "{source}"
            );
        }
    }

    #[test]
    #[wasm_bindgen_test]
    fn generic_param() {
        let source = r#"<T: Trait + Trait2<X, Y>, U, const N: usize>"#;
        let gp = parse_generic_params(source);
        let mut params = gp.into_iter();

        let GenericParamKind::Type(p1) = params.next().unwrap().kind() else {
            panic!("expected type param");
        };
        assert_eq!(p1.name().unwrap().text(), "T");
        let p1_bounds = p1.bounds().unwrap();
        let mut p1_bounds = p1_bounds.iter();

        assert_eq!(
            p1_bounds
                .next()
                .unwrap()
                .trait_bound()
                .unwrap()
                .path()
                .unwrap()
                .segments()
                .next()
                .unwrap()
                .ident()
                .unwrap()
                .text(),
            "Trait"
        );
        let p1_bounds_trait2 = p1_bounds.next().unwrap();

        assert_eq!(
            p1_bounds_trait2
                .trait_bound()
                .unwrap()
                .path()
                .unwrap()
                .segments()
                .next()
                .unwrap()
                .ident()
                .unwrap()
                .text(),
            "Trait2"
        );

        let GenericParamKind::Type(p2) = params.next().unwrap().kind() else {
            panic!("expected type param");
        };
        assert_eq!(p2.name().unwrap().text(), "U");

        let GenericParamKind::Const(p3) = params.next().unwrap().kind() else {
            panic!("expected const param");
        };
        assert_eq!(p3.name().unwrap().text(), "N");
        assert!(p3.ty().is_some());
    }

    #[test]
    #[wasm_bindgen_test]
    fn generic_arg() {
        let source = r#"<T, "foo">"#;
        let ga = parse_generic_arg(source);
        let mut args = ga.iter();

        let GenericArgKind::Type(_) = args.next().unwrap().kind() else {
            panic!("expected type arg");
        };
        let GenericArgKind::Const(a2) = args.next().unwrap().kind() else {
            panic!("expected const arg");
        };
        assert!(a2.expr().is_some());
    }

    #[test]
    #[wasm_bindgen_test]
    fn generic_arg_with_assoc_type() {
        let source = r#"<T, Output = u64>"#;
        let ga = parse_generic_arg(source);
        let mut args = ga.into_iter();

        let GenericArgKind::Type(_) = args.next().unwrap().kind() else {
            panic!("expected type arg");
        };
        let GenericArgKind::AssocType(a2) = args.next().unwrap().kind() else {
            panic!("expected associated type arg");
        };
        assert_eq!(a2.name().unwrap().text(), "Output");
        assert!(a2.ty().is_some());
    }

    #[test]
    #[wasm_bindgen_test]
    fn where_clause() {
        let source = r#"where
            T: Trait + Trait2<X, Y>
            *U: Trait3
            (T, U): Trait4 + Trait5
        "#;
        let wc = parse_where_clause(source);
        let mut count = 0;
        for pred in wc {
            let WherePredicateKind::Type(pred) = pred.kind() else {
                panic!("expected a type bound");
            };
            match count {
                0 => {
                    assert!(matches!(pred.ty().unwrap().kind(), TypeKind::Path(_)));
                    assert_eq!(pred.bounds().unwrap().iter().count(), 2);
                }
                1 => {
                    assert!(matches!(pred.ty().unwrap().kind(), TypeKind::Ptr(_)));
                    assert_eq!(pred.bounds().unwrap().iter().count(), 1);
                }
                2 => {
                    assert!(matches!(pred.ty().unwrap().kind(), TypeKind::Tuple(_)));
                    assert_eq!(pred.bounds().unwrap().iter().count(), 2);
                }
                _ => panic!("unexpected predicate"),
            }
            count += 1;
        }
        assert!(count == 3);
    }

    #[test]
    #[wasm_bindgen_test]
    fn generic_param_with_assoc_type() {
        let source = r#"<T: Iterator<Item = i32>>"#;
        let gp = parse_generic_params(source);
        let mut params = gp.into_iter();

        let GenericParamKind::Type(p1) = params.next().unwrap().kind() else {
            panic!("expected type param");
        };
        assert_eq!(p1.name().unwrap().text(), "T");

        let p1_bounds = p1.bounds().unwrap();
        let mut p1_bounds = p1_bounds.iter();

        let bound = p1_bounds.next().unwrap();
        let trait_ref = bound.trait_bound().unwrap();
        let trait_path = trait_ref.path().unwrap();
        assert_eq!(
            trait_path
                .segments()
                .next()
                .unwrap()
                .ident()
                .unwrap()
                .text(),
            "Iterator"
        );

        // Check generic args on the trait path's last segment
        let last_segment = trait_path.segments().next().unwrap();
        let generic_args = last_segment.generic_args().unwrap();
        let mut args = generic_args.into_iter();

        let GenericArgKind::AssocType(assoc_arg) = args.next().unwrap().kind() else {
            panic!("expected associated type arg");
        };
        assert_eq!(assoc_arg.name().unwrap().text(), "Item");
        assert!(assoc_arg.ty().is_some());
    }

    fn parse_func(source: &str) -> crate::ast::Func {
        let lexer = Lexer::new(source);
        let mut parser = Parser::new(lexer, RecoveryMode::Recover);
        parser.parse(FuncScope::default()).unwrap();
        crate::ast::Func::cast(parser.finish_to_node().0).unwrap()
    }

    fn parse_func_with_errors(source: &str) -> Vec<crate::ParseError> {
        let lexer = Lexer::new(source);
        let mut parser = Parser::new(lexer, RecoveryMode::Recover);
        parser.parse(FuncScope::default()).unwrap();
        parser.finish_to_node().1
    }

    fn uses_param_path(param: &UsesParam) -> super::super::Path {
        let TypeKind::Path(ty) = param.ty().expect("missing type key").kind() else {
            panic!("expected path type key");
        };
        ty.path().expect("missing path key")
    }

    #[test]
    #[wasm_bindgen_test]
    fn uses_clause_single_type() {
        let f = parse_func("fn f() uses Ctx {}");
        let uc = f.sig().uses_clause().expect("missing uses clause");
        assert!(uc.param_list().is_none());
        let p = uc.param().expect("expected single uses param");
        assert!(p.mut_token().is_none());
        let path = uses_param_path(&p);
        let seg = path.segments().next().unwrap();
        assert_eq!(seg.ident().unwrap().text(), "Ctx");
    }

    #[test]
    #[wasm_bindgen_test]
    fn uses_clause_single_mut_type() {
        let f = parse_func("fn f() uses mut Ctx {}");
        let uc = f.sig().uses_clause().expect("missing uses clause");
        let p = uc.param().expect("expected single uses param");
        assert!(p.mut_token().is_some());
        let path = uses_param_path(&p);
        let seg = path.segments().next().unwrap();
        assert_eq!(seg.ident().unwrap().text(), "Ctx");
    }

    #[test]
    #[wasm_bindgen_test]
    fn uses_clause_param_list_variants() {
        let f = parse_func("fn f() uses (Ctx, mut Storage, c: Ctx, f: mut Foo) {}");
        let uc = f.sig().uses_clause().expect("missing uses clause");
        let list = uc.param_list().expect("expected param list");
        let params: Vec<_> = list.iter().collect();
        assert_eq!(params.len(), 4);

        // 0: Ctx
        assert!(params[0].mut_token().is_none());
        let path0 = uses_param_path(&params[0]);
        let seg0 = path0.segments().next().unwrap();
        assert_eq!(seg0.ident().unwrap().text(), "Ctx");

        // 1: mut Storage
        assert!(params[1].mut_token().is_some());
        let path1 = uses_param_path(&params[1]);
        let seg1 = path1.segments().next().unwrap();
        assert_eq!(seg1.ident().unwrap().text(), "Storage");

        // 2: c: Ctx
        let n = params[2].name().expect("missing name");
        assert_eq!(n.syntax().text(), "c");
        let path2 = uses_param_path(&params[2]);
        let seg2 = path2.segments().next().unwrap();
        assert_eq!(seg2.ident().unwrap().text(), "Ctx");

        // 3: f: mut Foo
        assert!(params[3].mut_token().is_some());
        let n = params[3].name().expect("missing name");
        assert_eq!(n.syntax().text(), "f");
        let path3 = uses_param_path(&params[3]);
        let seg3 = path3.segments().next().unwrap();
        assert_eq!(seg3.ident().unwrap().text(), "Foo");
    }

    #[test]
    #[wasm_bindgen_test]
    fn uses_clause_rejects_legacy_typed_mut_prefix() {
        let errors = parse_func_with_errors("fn f() uses (mut x: Foo) {}");
        assert!(!errors.is_empty(), "expected parser error");
        assert!(errors.iter().any(|err| {
            err.msg()
                .contains("`uses` typed parameters use `name: mut Type`, not `mut name: Type`")
        }));
    }

    #[test]
    #[wasm_bindgen_test]
    fn uses_clause_accepts_pointer_type_keys() {
        let f = parse_func("fn f() uses (data: *Data, words: mut **Word) {}");
        let params = f
            .sig()
            .uses_clause()
            .unwrap()
            .param_list()
            .unwrap()
            .iter()
            .collect::<Vec<_>>();

        assert!(matches!(params[0].ty().unwrap().kind(), TypeKind::Ptr(_)));
        assert!(params[1].mut_token().is_some());
        let TypeKind::Ptr(outer) = params[1].ty().unwrap().kind() else {
            panic!("expected outer pointer type");
        };
        assert!(outer.star2().is_some());
    }

    #[test]
    #[wasm_bindgen_test]
    fn uses_clause_rejects_ref_and_own_modes_for_typed_params() {
        let errors = parse_func_with_errors("fn f() uses (x: ref Foo, y: own Foo) {}");
        assert!(!errors.is_empty(), "expected parser errors");
        assert!(errors.iter().any(|err| {
            err.msg()
                .contains("typed `uses` parameters only support `mut` and `mut?`; remove `ref`")
        }));
        assert!(errors.iter().any(|err| {
            err.msg()
                .contains("typed `uses` parameters only support `mut` and `mut?`; remove `own`")
        }));
    }
}
