use rowan::ast::AstNode;

use super::{AstChildren, ast_node, support};
use crate::{SyntaxKind as SK, SyntaxToken};

ast_node! {
    /// A type node.
    /// If you want to match a specific kind of type, use `[Type::kind]`.
    pub struct Type,
    SK::PtrType
    | SK::ModeType
    | SK::PathType
    | SK::CallType
    | SK::ExprType
    | SK::TraitFamilyType
    | SK::SelfType
    | SK::TupleType
    | SK::ArrayType
    | SK::NeverType
    | SK::QuoteHoleType
}
impl Type {
    pub fn kind(&self) -> TypeKind {
        match self.syntax().kind() {
            SK::PtrType => TypeKind::Ptr(AstNode::cast(self.syntax().clone()).unwrap()),
            SK::ModeType => TypeKind::Mode(AstNode::cast(self.syntax().clone()).unwrap()),
            SK::PathType => TypeKind::Path(AstNode::cast(self.syntax().clone()).unwrap()),
            SK::CallType => TypeKind::Call(AstNode::cast(self.syntax().clone()).unwrap()),
            SK::ExprType => TypeKind::Expr(AstNode::cast(self.syntax().clone()).unwrap()),
            SK::TraitFamilyType => {
                TypeKind::TraitFamily(AstNode::cast(self.syntax().clone()).unwrap())
            }
            SK::TupleType => TypeKind::Tuple(AstNode::cast(self.syntax().clone()).unwrap()),
            SK::ArrayType => TypeKind::Array(AstNode::cast(self.syntax().clone()).unwrap()),
            SK::NeverType => TypeKind::Never(AstNode::cast(self.syntax().clone()).unwrap()),
            SK::QuoteHoleType => TypeKind::QuoteHole(AstNode::cast(self.syntax().clone()).unwrap()),
            _ => unreachable!(),
        }
    }
}

ast_node! {
    /// A mode type.
    /// `ref T`, `mut T`, `mut? T`, `own T`
    pub struct ModeType,
    SK::ModeType,
}
impl ModeType {
    pub fn mode_token(&self) -> Option<SyntaxToken> {
        support::token(self.syntax(), SK::MutKw)
            .or_else(|| support::token(self.syntax(), SK::MaybeMutKw))
            .or_else(|| support::token(self.syntax(), SK::RefKw))
            .or_else(|| support::token(self.syntax(), SK::OwnKw))
    }

    pub fn mode(&self) -> Option<TypeMode> {
        let token = self.mode_token()?;
        match token.kind() {
            SK::MutKw => Some(TypeMode::Mut(token)),
            SK::MaybeMutKw => Some(TypeMode::MaybeMut(token)),
            SK::RefKw => Some(TypeMode::Ref(token)),
            SK::OwnKw => Some(TypeMode::Own(token)),
            _ => None,
        }
    }

    pub fn inner(&self) -> Option<Type> {
        support::child(self.syntax())
    }
}

#[derive(Debug, Clone, PartialEq, Eq, Hash)]
pub enum TypeMode {
    Mut(SyntaxToken),
    /// `mut?`: the item's mode.
    MaybeMut(SyntaxToken),
    Ref(SyntaxToken),
    Own(SyntaxToken),
}

ast_node! {
    /// A pointer type.
    /// `*i32` or `**i32`
    pub struct PtrType,
    SK::PtrType,
}
impl PtrType {
    /// Returns the `*` token.
    pub fn star(&self) -> Option<SyntaxToken> {
        support::token(self.syntax(), SK::Star)
    }

    /// Returns the `**` token.
    pub fn star2(&self) -> Option<SyntaxToken> {
        support::token(self.syntax(), SK::Star2)
    }

    /// Returns the type pointed to.
    pub fn inner(&self) -> Option<Type> {
        support::child(self.syntax())
    }
}

ast_node! {
    /// A path type.
    /// `foo::Type<T, U + 2>`
    pub struct PathType,
    SK::PathType
}
impl PathType {
    /// Returns the path of the type.
    pub fn path(&self) -> Option<super::Path> {
        support::child(self.syntax())
    }
}
impl super::GenericArgsOwner for PathType {}

ast_node! {
    /// A tuple type.
    /// `(i32, foo::Bar)`
    pub struct TupleType,
    SK::TupleType,
    IntoIterator<Item=Type>,
}
impl TupleType {
    pub fn l_paren(&self) -> Option<SyntaxToken> {
        support::token(self.syntax(), SK::LParen)
    }

    pub fn r_paren(&self) -> Option<SyntaxToken> {
        support::token(self.syntax(), SK::RParen)
    }

    /// Returns the types in the tuple.
    pub fn elem_tys(&self) -> AstChildren<Type> {
        support::children(self.syntax())
    }
}

ast_node! {
    /// An array type.
    /// `[i32; 4]`
    pub struct ArrayType,
    SK::ArrayType,
}
impl ArrayType {
    pub fn l_bracket(&self) -> Option<SyntaxToken> {
        support::token(self.syntax(), SK::LBracket)
    }

    pub fn r_bracket(&self) -> Option<SyntaxToken> {
        support::token(self.syntax(), SK::LBracket)
    }
    /// Returns the type of the array elements.
    pub fn elem_ty(&self) -> Option<Type> {
        support::child(self.syntax())
    }

    /// Returns the length of the array.
    pub fn len(&self) -> Option<super::Expr> {
        support::child(self.syntax())
    }
}

ast_node! {
    pub struct NeverType,
    SK::NeverType,
}

ast_node! {
    pub struct TraitFamilyType,
    SK::TraitFamilyType,
}
impl TraitFamilyType {
    pub fn trait_ref(&self) -> Option<super::TraitRef> {
        support::child(self.syntax())
    }
}

ast_node! {
    /// A call expression in type position, e.g., `Tree(u256, 3)` or `rpow(Pair, 2)<u32>`.
    pub struct CallType,
    SK::CallType,
}
impl CallType {
    pub fn callee(&self) -> Option<PathType> {
        support::child(self.syntax())
    }

    pub fn args(&self) -> Option<super::CallArgList> {
        support::child(self.syntax())
    }

    pub fn generic_args(&self) -> Option<super::GenericArgList> {
        support::child(self.syntax())
    }
}

ast_node! {
    /// A compile-time expression in type position, e.g., `if BIG { u256 } else { u64 }`.
    pub struct ExprType,
    SK::ExprType,
}
impl ExprType {
    pub fn expr(&self) -> Option<super::Expr> {
        support::child(self.syntax())
    }
}

ast_node! {
    /// `${ty}` in type position.
    pub struct QuoteHoleType,
    SK::QuoteHoleType,
}
impl QuoteHoleType {
    /// Whether this is a list splice `${..xs}`.
    pub fn is_spread(&self) -> bool {
        support::token(self.syntax(), SK::Dot2).is_some()
    }

    pub fn expr(&self) -> Option<super::Expr> {
        support::child(self.syntax())
    }
}

/// A specific kind of type.
#[derive(Debug, Clone, PartialEq, Eq, Hash, derive_more::From, derive_more::TryInto)]
pub enum TypeKind {
    Ptr(PtrType),
    Mode(ModeType),
    Path(PathType),
    Call(CallType),
    Expr(ExprType),
    TraitFamily(TraitFamilyType),
    Tuple(TupleType),
    Array(ArrayType),
    Never(NeverType),
    QuoteHole(QuoteHoleType),
}

#[cfg(test)]
mod tests {
    use derive_more::TryIntoError;
    use wasm_bindgen_test::wasm_bindgen_test;

    use super::*;
    use crate::{ast::prelude::*, lexer::Lexer, parser};

    fn parse_type<T>(source: &str) -> T
    where
        T: TryFrom<TypeKind, Error = TryIntoError<TypeKind>> + std::fmt::Debug,
    {
        let lexer = Lexer::new(source);
        let mut parser = parser::Parser::new(lexer, parser::RecoveryMode::Recover);
        let _ = parser::type_::parse_type(&mut parser, None);
        Type::cast(parser.finish_to_node().0)
            .unwrap()
            .kind()
            .try_into()
            .unwrap()
    }

    #[test]
    #[wasm_bindgen_test]
    fn ptr_type() {
        let ptr_ty: PtrType = parse_type("*i32");

        assert_eq!(ptr_ty.star().unwrap().text(), "*");
        assert!(matches!(ptr_ty.inner().unwrap().kind(), TypeKind::Path(_)));
    }

    #[test]
    #[wasm_bindgen_test]
    fn ptr_ptr_type() {
        let ptr_ty: PtrType = parse_type("**i32");

        assert_eq!(ptr_ty.star2().unwrap().text(), "**");
        assert!(matches!(ptr_ty.inner().unwrap().kind(), TypeKind::Path(_)));
    }

    #[test]
    #[wasm_bindgen_test]
    fn path_type() {
        let path_ty: PathType = parse_type("Foo::Bar<T, {U + 2}>");

        for (i, segment) in path_ty.path().unwrap().segments().enumerate() {
            match i {
                0 => assert_eq!(segment.ident().unwrap().text(), "Foo"),
                1 => {
                    assert_eq!(segment.ident().unwrap().text(), "Bar");
                    let generic_args = segment.generic_args().unwrap();
                    for (i, arg) in generic_args.iter().enumerate() {
                        match i {
                            0 => assert!(matches!(arg.kind(), crate::ast::GenericArgKind::Type(_))),
                            1 => {
                                assert!(matches!(arg.kind(), crate::ast::GenericArgKind::Const(_)))
                            }
                            _ => panic!(),
                        }
                    }
                }
                _ => panic!(),
            }
        }
    }

    #[test]
    #[wasm_bindgen_test]
    fn tuple_type() {
        let tuple_ty: TupleType = parse_type("((i32, u32), foo::Bar, *usize");

        for (i, ty) in tuple_ty.elem_tys().enumerate() {
            match i {
                0 => assert!(matches!(ty.kind(), TypeKind::Tuple(_))),
                1 => assert!(matches!(ty.kind(), TypeKind::Path(_))),
                2 => assert!(matches!(ty.kind(), TypeKind::Ptr(_))),
                _ => panic!(),
            }
        }
    }

    #[test]
    #[wasm_bindgen_test]
    fn array_type() {
        let array_ty: ArrayType = parse_type("[(i32, u32); 1]");

        assert!(matches!(
            array_ty.elem_ty().unwrap().kind(),
            TypeKind::Tuple(_)
        ));
        assert!(array_ty.len().is_some());
    }

    #[test]
    #[wasm_bindgen_test]
    fn mode_type() {
        let mode_ty: ModeType = parse_type("ref Foo");
        assert!(matches!(mode_ty.mode().unwrap(), TypeMode::Ref(_)));
        assert!(matches!(mode_ty.inner().unwrap().kind(), TypeKind::Path(_)));
    }
}
