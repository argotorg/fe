use parser::ast::{self, AttrListOwner, prelude::AstNode};

use super::{
    LazySpanAtom,
    attr::LazyAttrListSpan,
    define_lazy_span_node,
    expr::LazyExprSpan,
    params::{
        LazyFuncParamListSpan, LazyGenericParamListSpan, LazyTypeBoundListSpan, LazyUsesClauseSpan,
        LazyUsesParamSpan, LazyWhereClauseSpan,
    },
    pat::LazyPatSpan,
    path::LazyPathSpan,
    transition::SpanTransitionChain,
    types::{LazyTupleTypeSpan, LazyTySpan},
    use_tree::LazyUseAliasSpan,
};
use crate::{
    hir_def::{
        Body, Const, Contract, Enum, Func, Impl, ImplTrait, ItemKind, Mod, StaticAssert, Struct,
        TopLevelMod, Trait, TypeAlias, Use,
    },
    span::{
        DesugaredOrigin, DesugaredUseFocus, MsgDesugaredFocus,
        params::LazyTraitRefSpan,
        transition::{LazyArg, LazyTransitionFn, ResolvedOrigin, ResolvedOriginKind},
        use_tree::LazyUsePathSpan,
    },
};

define_lazy_span_node!(LazyTopModSpan, ast::Root);
impl<'db> LazyTopModSpan<'db> {
    pub fn new(t: TopLevelMod<'db>) -> Self {
        Self(SpanTransitionChain::new(t))
    }
}

define_lazy_span_node!(LazyItemSpan);
impl<'db> LazyItemSpan<'db> {
    pub fn new(i: ItemKind<'db>) -> Self {
        Self(SpanTransitionChain::new(i))
    }
}

define_lazy_span_node!(
    LazyFuncSignatureSpan,
    ast::FuncSignature,
    @token {
        (name, name),
    }
    @node {
        (generic_params, generic_params, LazyGenericParamListSpan),
        (where_clause, where_clause, LazyWhereClauseSpan),
        (params, params, LazyFuncParamListSpan),
        (ret_ty, ret_ty, LazyTySpan),
        (effects, uses_clause, LazyUsesClauseSpan),
    }
);

define_lazy_span_node!(
    LazyModSpan,
    ast::Mod,
    @token {
        (pub_kw, pub_kw),
        (unsafe_kw, unsafe_kw),
    }
    @node {
        (generate_provider, generate_provider, LazyWithProviderSpan),
        (generate_expr, generate_expr, LazyExprSpan),
        (attributes, attr_list, LazyAttrListSpan),
    }
);
impl<'db> LazyModSpan<'db> {
    pub fn new(m: Mod<'db>) -> Self {
        Self(crate::span::transition::SpanTransitionChain::new(m))
    }

    /// The module name token, including the original name of a desugared `msg`.
    pub fn name(mut self) -> LazySpanAtom<'db> {
        fn f(origin: ResolvedOrigin, _: LazyArg) -> ResolvedOrigin {
            origin
                .map(|node| ast::Mod::cast(node).and_then(|m| m.name()).map(Into::into))
                .map_desugared(|root, desugared| match desugared {
                    DesugaredOrigin::Msg(msg) => msg
                        .msg
                        .to_node(&root)
                        .name()
                        .map_or(ResolvedOriginKind::None, ResolvedOriginKind::Token),
                    other => ResolvedOriginKind::Desugared(root, other),
                })
        }

        self.0.push(LazyTransitionFn {
            f,
            arg: LazyArg::None,
        });
        LazySpanAtom(self.0)
    }
}

define_lazy_span_node!(
    LazyFuncSpan,
    ast::Func,
    @token {
        (pub_kw, pub_kw),
        (unsafe_kw, unsafe_kw),
        (const_kw, const_kw),
    }
    @node {
        (sig, signature_opt, LazyFuncSignatureSpan),
        (attributes, attr_list, LazyAttrListSpan),
    }
);
impl<'db> LazyFuncSpan<'db> {
    pub fn new(f: Func<'db>) -> Self {
        Self(crate::span::transition::SpanTransitionChain::new(f))
    }

    pub fn name(self) -> LazySpanAtom<'db> {
        self.sig().name()
    }

    pub fn effects(mut self) -> LazyUsesClauseSpan<'db> {
        fn f(origin: ResolvedOrigin, _: LazyArg) -> ResolvedOrigin {
            origin.map(|node| {
                ast::Func::cast(node)
                    .map(|f| f.sig())
                    .and_then(|sig| sig.uses_clause())
                    .map(|n| n.syntax().clone().into())
            })
        }

        self.0.push(LazyTransitionFn {
            f,
            arg: LazyArg::None,
        });
        LazyUsesClauseSpan(self.0)
    }

    pub fn where_clause(self) -> LazyWhereClauseSpan<'db> {
        self.sig().where_clause()
    }

    pub fn params(mut self) -> LazyFuncParamListSpan<'db> {
        fn f(origin: ResolvedOrigin, _: LazyArg) -> ResolvedOrigin {
            origin.map(|node| {
                ast::Func::cast(node)
                    .map(|f| f.sig())
                    .and_then(|sig| sig.params())
                    .map(|n| n.syntax().clone().into())
            })
        }

        self.0.push(LazyTransitionFn {
            f,
            arg: LazyArg::None,
        });
        LazyFuncParamListSpan(self.0)
    }

    pub fn ret_ty(self) -> LazyTySpan<'db> {
        self.sig().ret_ty()
    }

    pub fn generic_params(self) -> LazyGenericParamListSpan<'db> {
        self.sig().generic_params()
    }
}

define_lazy_span_node!(
    LazyStructSpan,
    ast::Struct,
    // Note: `name` is handled specially below to support msg desugared structs
    @token {
        (pub_kw, pub_kw),
        (unsafe_kw, unsafe_kw),
    }
    @node {
        (attributes, attr_list, LazyAttrListSpan),
        (generic_params, generic_params, LazyGenericParamListSpan),
        (where_clause, where_clause, LazyWhereClauseSpan),
        (fields, fields, LazyFieldDefListSpan),
    }
);
impl<'db> LazyStructSpan<'db> {
    pub fn new(s: Struct<'db>) -> Self {
        Self(SpanTransitionChain::new(s))
    }

    /// Re-anchors `#[abi]`, `#[event]`, and `#[error]` desugared structs at
    /// their source syntax node while preserving default spans elsewhere.
    pub fn source(mut self) -> Self {
        fn f(origin: ResolvedOrigin, _: LazyArg) -> ResolvedOrigin {
            source_struct_origin(origin)
        }
        self.0.push(LazyTransitionFn {
            f,
            arg: LazyArg::None,
        });
        self
    }

    /// Resolves attributes against the original syntax for plain and desugared structs
    /// (`#[abi]`, `#[event]`, `#[error]`, and `msg` variants).
    pub fn source_attributes(mut self) -> LazyAttrListSpan<'db> {
        fn f(origin: ResolvedOrigin, _: LazyArg) -> ResolvedOrigin {
            source_struct_origin(origin)
                .map(|node| {
                    ast::Struct::cast(node)
                        .and_then(|n| n.attr_list())
                        .map(|n| n.syntax().clone().into())
                })
                .map_desugared(|root, desugared| {
                    let attr_list = match desugared {
                        DesugaredOrigin::Msg(msg) => msg
                            .variant_idx
                            .and_then(|idx| msg.msg.to_node(&root).variants()?.into_iter().nth(idx))
                            .and_then(|v| v.attr_list()),
                        other => return ResolvedOriginKind::Desugared(root, other),
                    };
                    attr_list.map_or(ResolvedOriginKind::None, |n| {
                        ResolvedOriginKind::Node(n.syntax().clone())
                    })
                })
        }
        self.0.push(LazyTransitionFn {
            f,
            arg: LazyArg::None,
        });
        LazyAttrListSpan(self.0)
    }

    /// Resolves field `idx` against the original syntax for plain and desugared structs
    /// (`#[abi]`, `#[event]`, `#[error]`, and `msg` variants).
    pub fn source_field(mut self, idx: usize) -> LazyFieldDefSpan<'db> {
        fn f(origin: ResolvedOrigin, arg: LazyArg) -> ResolvedOrigin {
            let LazyArg::Idx(idx) = arg else {
                unreachable!("source_field expects index argument");
            };
            source_struct_origin(origin)
                .map(|node| {
                    ast::Struct::cast(node)
                        .and_then(|n| n.fields()?.into_iter().nth(idx))
                        .map(|n| n.syntax().clone().into())
                })
                .map_desugared(|root, desugared| {
                    let field = match desugared {
                        DesugaredOrigin::Msg(msg) => msg
                            .variant_idx
                            .and_then(|v_idx| {
                                msg.msg.to_node(&root).variants()?.into_iter().nth(v_idx)
                            })
                            .and_then(|v| v.params()?.into_iter().nth(idx)),
                        other => return ResolvedOriginKind::Desugared(root, other),
                    };
                    field.map_or(ResolvedOriginKind::None, |n| {
                        ResolvedOriginKind::Node(n.syntax().clone())
                    })
                })
        }
        self.0.push(LazyTransitionFn {
            f,
            arg: LazyArg::Idx(idx),
        });
        LazyFieldDefSpan(self.0)
    }

    /// Returns the span of the struct name.
    /// For msg-desugared structs, this points to the variant name in the original msg block.
    pub fn name(mut self) -> LazySpanAtom<'db> {
        fn f(origin: ResolvedOrigin, _: LazyArg) -> ResolvedOrigin {
            origin
                .map(|node| {
                    ast::Struct::cast(node)
                        .and_then(|n| n.name())
                        .map(Into::into)
                })
                .map_desugared(|root, desugared| match desugared {
                    DesugaredOrigin::Msg(mut msg) => {
                        msg.focus = MsgDesugaredFocus::VariantName;
                        ResolvedOriginKind::Desugared(root, DesugaredOrigin::Msg(msg))
                    }
                    other => ResolvedOriginKind::Desugared(root, other),
                })
        }
        self.0.push(LazyTransitionFn {
            f,
            arg: LazyArg::None,
        });
        LazySpanAtom(self.0)
    }
}

fn source_struct_origin(origin: ResolvedOrigin) -> ResolvedOrigin {
    origin.map_desugared(|root, desugared| {
        let ptr = match desugared {
            DesugaredOrigin::AbiStruct(s) => s.abi_struct,
            DesugaredOrigin::Event(s) => s.event_struct,
            DesugaredOrigin::Error(s) => s.error_struct,
            other => return ResolvedOriginKind::Desugared(root, other),
        };
        ResolvedOriginKind::Node(ptr.to_node(&root).syntax().clone())
    })
}

define_lazy_span_node!(
    LazyContractSpan,
    ast::Contract,
    @token {
        (pub_kw, pub_kw),
        (unsafe_kw, unsafe_kw),
        (name, name),
    }
    @node {
        (attributes, attr_list, LazyAttrListSpan),
        (effects, uses_clause, LazyUsesClauseSpan),
        (fields, fields, LazyContractFieldsSpan),
        (init_block, init_block, LazyContractInitSpan),
    }
);
impl<'db> LazyContractSpan<'db> {
    pub fn new(c: Contract<'db>) -> Self {
        Self(crate::span::transition::SpanTransitionChain::new(c))
    }
}

define_lazy_span_node!(
    LazyEnumSpan,
    ast::Enum,
    @token {
        (pub_kw, pub_kw),
        (unsafe_kw, unsafe_kw),
        (name, name),
    }
    @node {
        (attributes, attr_list, LazyAttrListSpan),
        (generic_params, generic_params, LazyGenericParamListSpan),
        (where_clause, where_clause, LazyWhereClauseSpan),
        (variants, variants, LazyVariantDefListSpan),
    }
);
impl<'db> LazyEnumSpan<'db> {
    pub fn new(e: Enum<'db>) -> Self {
        Self(crate::span::transition::SpanTransitionChain::new(e))
    }
}

define_lazy_span_node!(
    LazyTypeAliasSpan,
    ast::TypeAlias,
    @token {
        (pub_kw, pub_kw),
        (unsafe_kw, unsafe_kw),
        (alias, alias),
    }
    @node {
        (attributes, attr_list, LazyAttrListSpan),
        (generic_params, generic_params, LazyGenericParamListSpan),
        (ty, ty, LazyTySpan),
    }
);
impl<'db> LazyTypeAliasSpan<'db> {
    pub fn new(t: TypeAlias<'db>) -> Self {
        Self(crate::span::transition::SpanTransitionChain::new(t))
    }
}

define_lazy_span_node!(
    LazyImplSpan,
    ast::Impl,
    @node {
        (attributes, attr_list, LazyAttrListSpan),
        (generic_params, generic_params, LazyGenericParamListSpan),
        (where_clause, where_clause, LazyWhereClauseSpan),
        (target_ty, ty, LazyTySpan),
        (item_list, item_list, LazyImplItemListSpan),
    }
);
impl<'db> LazyImplSpan<'db> {
    pub fn new(i: Impl<'db>) -> Self {
        Self(crate::span::transition::SpanTransitionChain::new(i))
    }

    pub fn associated_const(self, idx: usize) -> LazyTraitConstSpan<'db> {
        self.item_list().assoc_const(idx)
    }
}

define_lazy_span_node!(LazyImplItemListSpan, ast::ImplItemList,);

impl<'db> LazyImplItemListSpan<'db> {
    pub fn assoc_const(mut self, idx: usize) -> LazyTraitConstSpan<'db> {
        use crate::span::transition::{LazyArg, LazyTransitionFn, ResolvedOrigin};
        use parser::ast::prelude::*;

        fn f(origin: ResolvedOrigin, arg: LazyArg) -> ResolvedOrigin {
            let idx = match arg {
                LazyArg::Idx(idx) => idx,
                _ => unreachable!(),
            };

            origin.map(|node| {
                ast::ImplItemList::cast(node)
                    .and_then(|list| {
                        list.into_iter()
                            .filter_map(|item| match item.kind() {
                                ast::ImplItemKind::Const(c) => Some(c),
                                _ => None,
                            })
                            .nth(idx)
                    })
                    .map(|n| n.syntax().clone().into())
            })
        }

        let lazy_transition = LazyTransitionFn {
            f,
            arg: LazyArg::Idx(idx),
        };
        self.0.push(lazy_transition);
        LazyTraitConstSpan(self.0)
    }
}

define_lazy_span_node!(
    LazyTraitSpan,
    ast::Trait,
    @token {
        (pub_kw, pub_kw),
        (unsafe_kw, unsafe_kw),
        (name, name),
    }
    @node {
        (attributes, attr_list, LazyAttrListSpan),
        (generic_params, generic_params, LazyGenericParamListSpan),
        (super_traits, super_trait_list, LazySuperTraitListSpan),
        (where_clause, where_clause, LazyWhereClauseSpan),
        (item_list, item_list, LazyTraitItemListSpan),
    }
);
impl<'db> LazyTraitSpan<'db> {
    pub fn new(t: Trait<'db>) -> Self {
        Self(crate::span::transition::SpanTransitionChain::new(t))
    }

    pub fn associated_const(self, idx: usize) -> LazyTraitConstSpan<'db> {
        self.item_list().assoc_const(idx)
    }
}

define_lazy_span_node!(
    LazySuperTraitListSpan,
    ast::SuperTraitList,
    @idx {
        (super_trait, LazyTraitRefSpan),
    }
);

define_lazy_span_node!(LazyTraitItemListSpan, ast::TraitItemList,);

impl<'db> LazyTraitItemListSpan<'db> {
    pub fn assoc_type(mut self, idx: usize) -> LazyTraitTypeSpan<'db> {
        use crate::span::transition::{LazyArg, LazyTransitionFn, ResolvedOrigin};
        use parser::ast::prelude::*;

        fn f(origin: ResolvedOrigin, arg: LazyArg) -> ResolvedOrigin {
            let idx = match arg {
                LazyArg::Idx(idx) => idx,
                _ => unreachable!(),
            };

            origin.map(|node| {
                ast::TraitItemList::cast(node)
                    .and_then(|list| {
                        // Associated types and shapes, in order.
                        list.into_iter()
                            .filter_map(|item| match item.kind() {
                                ast::TraitItemKind::Type(ty) => Some(ty.syntax().clone()),
                                ast::TraitItemKind::Shape(shape) => Some(shape.syntax().clone()),
                                _ => None,
                            })
                            .nth(idx)
                    })
                    .map(Into::into)
            })
        }

        let lazy_transition = LazyTransitionFn {
            f,
            arg: LazyArg::Idx(idx),
        };
        self.0.push(lazy_transition);
        LazyTraitTypeSpan(self.0)
    }

    pub fn assoc_const(mut self, idx: usize) -> LazyTraitConstSpan<'db> {
        use crate::span::transition::{LazyArg, LazyTransitionFn, ResolvedOrigin};
        use parser::ast::prelude::*;

        fn f(origin: ResolvedOrigin, arg: LazyArg) -> ResolvedOrigin {
            let idx = match arg {
                LazyArg::Idx(idx) => idx,
                _ => unreachable!(),
            };

            origin.map(|node| {
                ast::TraitItemList::cast(node)
                    .and_then(|list| {
                        list.into_iter()
                            .filter_map(|item| match item.kind() {
                                ast::TraitItemKind::Const(c) => Some(c),
                                _ => None,
                            })
                            .nth(idx)
                    })
                    .map(|n| n.syntax().clone().into())
            })
        }

        let lazy_transition = LazyTransitionFn {
            f,
            arg: LazyArg::Idx(idx),
        };
        self.0.push(lazy_transition);
        LazyTraitConstSpan(self.0)
    }

    /// The `idx`-th effect row, `uses E = (..)`.
    pub fn assoc_row(mut self, idx: usize) -> LazyTraitUsesSpan<'db> {
        use crate::span::transition::{LazyArg, LazyTransitionFn, ResolvedOrigin};
        use parser::ast::prelude::*;

        fn f(origin: ResolvedOrigin, arg: LazyArg) -> ResolvedOrigin {
            let idx = match arg {
                LazyArg::Idx(idx) => idx,
                _ => unreachable!(),
            };

            origin.map(|node| {
                ast::TraitItemList::cast(node)
                    .and_then(|list| {
                        list.into_iter()
                            .filter_map(|item| match item.kind() {
                                ast::TraitItemKind::Uses(row) => Some(row),
                                _ => None,
                            })
                            .nth(idx)
                    })
                    .map(|n| n.syntax().clone().into())
            })
        }

        let lazy_transition = LazyTransitionFn {
            f,
            arg: LazyArg::Idx(idx),
        };
        self.0.push(lazy_transition);
        LazyTraitUsesSpan(self.0)
    }
}

define_lazy_span_node!(
    LazyTraitUsesSpan,
    ast::TraitUsesItem,
    @token {
        (name, name),
    }
);
impl<'db> LazyTraitUsesSpan<'db> {
    /// The row's `idx`-th effect, in either `= (..)` or the single-effect
    /// form.
    pub fn param_idx(mut self, idx: usize) -> LazyUsesParamSpan<'db> {
        use crate::span::transition::{LazyArg, LazyTransitionFn, ResolvedOrigin};
        use parser::ast::prelude::*;

        fn f(origin: ResolvedOrigin, arg: LazyArg) -> ResolvedOrigin {
            let idx = match arg {
                LazyArg::Idx(idx) => idx,
                _ => unreachable!(),
            };
            origin.map(|node| {
                ast::TraitUsesItem::cast(node).and_then(|row| {
                    if let Some(list) = row.param_list() {
                        list.into_iter().nth(idx).map(|n| n.syntax().clone().into())
                    } else if idx == 0 {
                        row.param().map(|n| n.syntax().clone().into())
                    } else {
                        None
                    }
                })
            })
        }

        self.0.push(LazyTransitionFn {
            f,
            arg: LazyArg::Idx(idx),
        });
        LazyUsesParamSpan(self.0)
    }
}

define_lazy_span_node!(
    LazyTraitTypeSpan,
    ast::TraitTypeItem,
    @node {
        (bounds, bounds, LazyTypeBoundListSpan),
        (attributes, attr_list, LazyAttrListSpan),
    }
);
impl<'db> LazyTraitTypeSpan<'db> {
    /// The item's name, after `type`, or after `shape` for an associated
    /// shape.
    pub fn name(mut self) -> LazySpanAtom<'db> {
        fn f(origin: ResolvedOrigin, _: LazyArg) -> ResolvedOrigin {
            origin.map(|node| {
                ast::TraitTypeItem::cast(node.clone())
                    .and_then(|item| item.name())
                    .or_else(|| ast::TraitShapeItem::cast(node)?.name())
                    .map(Into::into)
            })
        }

        self.0.push(LazyTransitionFn {
            f,
            arg: LazyArg::None,
        });
        LazySpanAtom(self.0)
    }

    /// The associated type's definition or default, as in `type Out = u8`.
    /// For the `type Return` that a `msg` variant generates, this is the
    /// variant's written return type, which the definition is lowered from,
    /// so the paths in it have their written spans.
    pub fn ty(mut self) -> LazyTySpan<'db> {
        fn f(origin: ResolvedOrigin, _: LazyArg) -> ResolvedOrigin {
            origin
                .map(|node| {
                    ast::TraitTypeItem::cast(node.clone())
                        .and_then(|item| item.ty())
                        .or_else(|| ast::TraitShapeItem::cast(node)?.ty())
                        .map(|ty| ty.syntax().clone().into())
                })
                .map_desugared(|root, desugared| match desugared {
                    DesugaredOrigin::Msg(msg) => {
                        let ret_ty = msg.variant_idx.and_then(|idx| {
                            msg.msg
                                .to_node(&root)
                                .variants()?
                                .into_iter()
                                .nth(idx)?
                                .ret_ty()
                        });
                        match ret_ty {
                            Some(ty) => ResolvedOriginKind::Node(ty.syntax().clone()),
                            None => ResolvedOriginKind::Desugared(root, DesugaredOrigin::Msg(msg)),
                        }
                    }
                    other => ResolvedOriginKind::Desugared(root, other),
                })
        }

        self.0.push(LazyTransitionFn {
            f,
            arg: LazyArg::None,
        });
        LazyTySpan(self.0)
    }
}

define_lazy_span_node!(
    LazyTraitConstSpan,
    ast::TraitConstItem,
    @token {
        (name, name),
    }
    @node {
        (ty, ty, LazyTySpan),
        (attributes, attr_list, LazyAttrListSpan),
    }
);

define_lazy_span_node!(
    LazyImplTraitSpan,
    ast::ImplTrait,
    @node {
        (derive_provider, derive_provider, LazyWithProviderSpan),
        (attributes, attr_list, LazyAttrListSpan),
        (generic_params, generic_params, LazyGenericParamListSpan),
        (where_clause, where_clause, LazyWhereClauseSpan),
        (trait_ref, trait_ref, LazyTraitRefSpan),
        (ty, ty, LazyTySpan),
        (item_list, item_list, LazyTraitItemListSpan),
    }
);
impl<'db> LazyImplTraitSpan<'db> {
    pub fn new(i: ImplTrait<'db>) -> Self {
        Self(crate::span::transition::SpanTransitionChain::new(i))
    }

    pub fn associated_type(self, idx: usize) -> LazyTraitTypeSpan<'db> {
        self.item_list().assoc_type(idx)
    }

    pub fn associated_const(self, idx: usize) -> LazyTraitConstSpan<'db> {
        self.item_list().assoc_const(idx)
    }
}

define_lazy_span_node!(
    LazyConstSpan,
    ast::Const,
    @token {
        (name, name),
    }
    @node {
        (attributes, attr_list, LazyAttrListSpan),
        (ty, ty, LazyTySpan),
        (effects, uses_clause, LazyUsesClauseSpan),
    }
);
impl<'db> LazyConstSpan<'db> {
    pub fn new(c: Const<'db>) -> Self {
        Self(crate::span::transition::SpanTransitionChain::new(c))
    }
}

define_lazy_span_node!(
    LazyStaticAssertSpan,
    ast::StaticAssert,
    @node {
        (attributes, attr_list, LazyAttrListSpan),
        (condition, condition, LazyExprSpan),
    }
);
impl<'db> LazyStaticAssertSpan<'db> {
    pub fn new(a: StaticAssert<'db>) -> Self {
        Self(crate::span::transition::SpanTransitionChain::new(a))
    }
}

define_lazy_span_node!(
    LazyUseSpan,
    ast::Use,
    @node {
        (attributes, attr_list, LazyAttrListSpan),
    }
);
impl<'db> LazyUseSpan<'db> {
    pub fn new(u: Use<'db>) -> Self {
        Self(crate::span::transition::SpanTransitionChain::new(u))
    }

    pub fn path(mut self) -> LazyUsePathSpan<'db> {
        fn f(origin: ResolvedOrigin, _: LazyArg) -> ResolvedOrigin {
            origin
                .map(|node| {
                    ast::Use::cast(node)
                        .and_then(|use_| use_.use_tree())
                        .and_then(|tree| tree.path())
                        .map(|n| n.syntax().clone().into())
                })
                .map_desugared(|root, desugared| match desugared {
                    DesugaredOrigin::Use(mut use_) => {
                        use_.focus = DesugaredUseFocus::Path;
                        ResolvedOriginKind::Desugared(root, DesugaredOrigin::Use(use_))
                    }
                    _ => ResolvedOriginKind::None,
                })
        }

        let lazy_transition = LazyTransitionFn {
            f,
            arg: LazyArg::None,
        };

        self.0.push(lazy_transition);
        LazyUsePathSpan(self.0)
    }

    pub fn alias(mut self) -> LazyUseAliasSpan<'db> {
        fn f(origin: ResolvedOrigin, _: LazyArg) -> ResolvedOrigin {
            origin
                .map(|node| {
                    ast::Use::cast(node)
                        .and_then(|use_| use_.use_tree())
                        .and_then(|tree| tree.alias())
                        .map(|n| n.syntax().clone().into())
                })
                .map_desugared(|root, desugared| match desugared {
                    DesugaredOrigin::Use(mut use_) => {
                        use_.focus = DesugaredUseFocus::Alias;
                        ResolvedOriginKind::Desugared(root, DesugaredOrigin::Use(use_))
                    }
                    _ => ResolvedOriginKind::None,
                })
        }

        let lazy_transition = LazyTransitionFn {
            f,
            arg: LazyArg::None,
        };

        self.0.push(lazy_transition);
        LazyUseAliasSpan(self.0)
    }
}

define_lazy_span_node!(LazyBodySpan, ast::Expr);
impl<'db> LazyBodySpan<'db> {
    pub fn new(b: Body<'db>) -> Self {
        Self(crate::span::transition::SpanTransitionChain::new(b))
    }
}

define_lazy_span_node!(
    LazyContractFieldsSpan,
    ast::ContractFields,
    @idx {
        (field, LazyFieldDefSpan),
    }
);

define_lazy_span_node!(
    LazyContractInitSpan,
    ast::ContractInit,
    @node {
        (params, params, LazyFuncParamListSpan),
        (effects, uses_clause, LazyUsesClauseSpan),
        (body, body, LazyBodySpan),
    }
);

impl<'db> LazyContractSpan<'db> {
    /// Nth recv span
    pub fn recv(mut self, idx: usize) -> LazyContractRecvSpan<'db> {
        use crate::span::transition::{LazyArg, LazyTransitionFn, ResolvedOrigin};
        use parser::ast::prelude::*;

        fn f(origin: ResolvedOrigin, arg: LazyArg) -> ResolvedOrigin {
            let idx = match arg {
                crate::span::transition::LazyArg::Idx(i) => i,
                _ => 0,
            };
            origin.map(|node| {
                ast::Contract::cast(node)
                    .and_then(|c| c.recvs().nth(idx))
                    .map(|n| n.syntax().clone().into())
            })
        }

        self.0.push(LazyTransitionFn {
            f,
            arg: LazyArg::Idx(idx),
        });
        LazyContractRecvSpan(self.0)
    }
}

define_lazy_span_node!(
    LazyContractRecvSpan,
    ast::ContractRecv,
    @node {
        (path, path, LazyPathSpan),
        (arms, arms, LazyRecvArmListSpan),
    }
);

define_lazy_span_node!(
    LazyRecvArmListSpan,
    ast::RecvArmList,
    @idx {
        (arm, LazyRecvArmSpan),
    }
);

define_lazy_span_node!(
    LazyRecvArmSpan,
    ast::RecvArm,
    @node {
        (pat, pat, LazyPatSpan),
        (ret_ty, ret_ty, LazyTySpan),
        (effects, uses_clause, LazyUsesClauseSpan),
        (body, body, LazyBodySpan),
    }
);

define_lazy_span_node!(
    LazyFieldDefListSpan,
    ast::RecordFieldDefList,
    @idx {
        (field, LazyFieldDefSpan),
    }
);

define_lazy_span_node!(
    LazyFieldDefSpan,
    ast::RecordFieldDef,
    @token {
        (pub_span, pub_kw),
    }
    @node {
        (attributes, attr_list, LazyAttrListSpan),
        (ty, ty, LazyTySpan),
    }
);
impl<'db> LazyFieldDefSpan<'db> {
    /// Returns the span of the field name. A tuple struct field has no name,
    /// so this falls back to the whole field.
    pub fn name(mut self) -> LazySpanAtom<'db> {
        fn f(origin: ResolvedOrigin, _: LazyArg) -> ResolvedOrigin {
            origin.map(|node| {
                ast::RecordFieldDef::cast(node).map(|field| match field.name() {
                    Some(name) => name.into(),
                    None => field.syntax().clone().into(),
                })
            })
        }
        self.0.push(LazyTransitionFn {
            f,
            arg: LazyArg::None,
        });
        LazySpanAtom(self.0)
    }
}

define_lazy_span_node!(
    LazyVariantDefListSpan,
    ast::VariantDefList,
    @idx {
        (variant, LazyVariantDefSpan),
    }
);

define_lazy_span_node!(
    LazyVariantDefSpan,
    ast::VariantDef,
    @token {
        (name, name),
    }
    @node {
        (fields, fields, LazyFieldDefListSpan),
        (attributes, attr_list, LazyAttrListSpan),
        (tuple_type, tuple_type, LazyTupleTypeSpan),
    }
);

#[cfg(test)]
mod tests {

    use crate::{
        hir_def::{Enum, Func, Mod, Struct, TypeAlias, Use},
        test_db::TestDb,
    };

    #[test]
    fn top_mod_span() {
        let mut db = TestDb::default();

        let text = r#"
            mod foo {
                fn bar() {}
            }

            mod baz {
                fn qux() {}
            }
        "#;

        let file = db.standalone_file(text);
        let item_tree = db.parse_source(file);
        let top_mod = item_tree.top_mod;
        assert_eq!(text, db.text_at(top_mod, &top_mod.span()));
    }

    #[test]
    fn mod_span() {
        let mut db = TestDb::default();

        let text = r#"

            mod foo {
                fn bar() {}
            }
        "#;

        let file = db.standalone_file(text);
        let mod_ = db.expect_item::<Mod>(file);
        let top_mod = mod_.top_mod(&db);
        let mod_span = mod_.span();
        assert_eq!(
            r#"mod foo {
                fn bar() {}
            }"#,
            db.text_at(top_mod, &mod_span)
        );
        assert_eq!("foo", db.text_at(top_mod, &mod_span.name()));
    }

    #[test]
    fn msg_mod_span() {
        let mut db = TestDb::default();
        let text = "msg TokenMsg { Mint { amount: u256 } -> bool, GetSupply -> u256 }";
        let file = db.standalone_file(text);
        let mod_ = db.expect_item::<Mod>(file);
        let top_mod = mod_.top_mod(&db);

        assert_eq!(text, db.text_at(top_mod, &mod_.span()));
        assert_eq!("TokenMsg", db.text_at(top_mod, &mod_.span().name()));
    }

    #[test]
    fn fn_span() {
        let mut db = TestDb::default();

        let text = r#"
            fn my_func<T: Debug, U, const LEN: usize>(x: u32, _ y: foo::Bar<2>) -> FooResult
                where U: Add
        "#;

        let file = db.standalone_file(text);
        let fn_ = db.expect_item::<Func>(file);
        let top_mod = fn_.top_mod(&db);
        assert_eq!("my_func", db.text_at(top_mod, &fn_.span().name()));

        let generic_params = fn_.span().generic_params();
        let type_generic_param_1 = generic_params.clone().param(0).into_type_param();
        let type_generic_param_2 = generic_params.clone().param(1).into_type_param();
        let const_generic_param = generic_params.clone().param(2).into_const_param();

        assert_eq!(
            "T",
            db.text_at(top_mod, &type_generic_param_1.clone().name())
        );
        assert_eq!(
            "Debug",
            db.text_at(top_mod, &type_generic_param_1.bounds().bound(0))
        );
        assert_eq!("U", db.text_at(top_mod, &type_generic_param_2.name()));
        assert_eq!(
            "const",
            db.text_at(top_mod, &const_generic_param.clone().const_token())
        );
        assert_eq!(
            "LEN",
            db.text_at(top_mod, &const_generic_param.clone().name())
        );
        assert_eq!("usize", db.text_at(top_mod, &const_generic_param.ty()));

        let param_1 = fn_.span().params().param(0);
        let param_2 = fn_.span().params().param(1);

        assert_eq!("x", db.text_at(top_mod, &param_1.clone().name()));
        assert_eq!("u32", db.text_at(top_mod, &param_1.ty()));
        assert_eq!("y", db.text_at(top_mod, &param_2.clone().name()));
        assert_eq!("foo::Bar<2>", db.text_at(top_mod, &param_2.ty()));

        assert_eq!("FooResult", db.text_at(top_mod, &fn_.span().ret_ty()));

        let where_clause = fn_.span().where_clause();
        let where_predicate = where_clause.clone().predicate(0);
        assert_eq!(
            "where",
            db.text_at(top_mod, &where_clause.clone().where_token())
        );
        assert_eq!("U", db.text_at(top_mod, &where_predicate.clone().ty()));
        assert_eq!(": Add", db.text_at(top_mod, &where_predicate.bounds()));
    }

    #[test]
    fn struct_span() {
        let mut db = TestDb::default();

        let text = r#"
            struct Foo {
                x: u32
                pub y: foo::Bar<2>
            }"#;

        let file = db.standalone_file(text);
        let struct_ = db.expect_item::<Struct>(file);
        let top_mod = struct_.top_mod(&db);
        assert_eq!("Foo", db.text_at(top_mod, &struct_.span().name()));

        let fields = struct_.span().fields();
        let field_1 = fields.clone().field(0);
        let field_2 = fields.clone().field(1);

        assert_eq!("x", db.text_at(top_mod, &field_1.clone().name()));
        assert_eq!("u32", db.text_at(top_mod, &field_1.ty()));

        assert_eq!("pub", db.text_at(top_mod, &field_2.clone().pub_span()));
        assert_eq!("y", db.text_at(top_mod, &field_2.clone().name()));
        assert_eq!("foo::Bar<2>", db.text_at(top_mod, &field_2.clone().ty()));
    }

    #[test]
    fn enum_span() {
        let mut db = TestDb::default();

        let text = r#"
            enum Foo {
                Bar
                Baz(u32, i32)
                Bux {
                    x: i8
                    y: u8
                }
            }"#;

        let file = db.standalone_file(text);
        let enum_ = db.expect_item::<Enum>(file);
        let top_mod = enum_.top_mod(&db);
        assert_eq!("Foo", db.text_at(top_mod, &enum_.span().name()));

        let variants = enum_.span().variants();
        let variant_1 = variants.clone().variant(0);
        let variant_2 = variants.clone().variant(1);
        let variant_3 = variants.clone().variant(2);

        assert_eq!("Bar", db.text_at(top_mod, &variant_1.clone().name()));
        assert_eq!("Baz", db.text_at(top_mod, &variant_2.clone().name()));
        assert_eq!("(u32, i32)", db.text_at(top_mod, &variant_2.tuple_type()));
        assert_eq!("Bux", db.text_at(top_mod, &variant_3.clone().name()));
        assert!(db.text_at(top_mod, &variant_3.fields()).contains("x: i8"));
    }

    #[test]
    fn type_alias_span() {
        let mut db = TestDb::default();

        let text = r#"
            pub type Foo = u32
        "#;

        let file = db.standalone_file(text);
        let alias = db.expect_item::<TypeAlias>(file);
        let top_mod = alias.top_mod(&db);
        assert_eq!("Foo", db.text_at(top_mod, &alias.span().alias()));
        assert_eq!("u32", db.text_at(top_mod, &alias.span().ty()));
        assert_eq!("pub", db.text_at(top_mod, &alias.span().pub_kw()));
    }

    #[test]
    fn use_span() {
        let mut db = TestDb::default();

        let text = r#"
            use foo::bar::baz::Trait as _
        "#;

        let file = db.standalone_file(text);
        let uses = db.expect_items::<Use>(file);
        let use_ = uses
            .into_iter()
            .find(|use_| !use_.is_synthetic_use(&db))
            .unwrap();

        let top_mod = use_.top_mod(&db);
        assert_eq!("foo", db.text_at(top_mod, &use_.span().path().segment(0)));
        assert_eq!("bar", db.text_at(top_mod, &use_.span().path().segment(1)));
        assert_eq!("baz", db.text_at(top_mod, &use_.span().path().segment(2)));
        assert_eq!("Trait", db.text_at(top_mod, &use_.span().path().segment(3)));
        assert_eq!("as _", db.text_at(top_mod, &use_.span().alias()));
        assert_eq!("_", db.text_at(top_mod, &use_.span().alias().name()));
    }

    #[test]
    fn use_span_desugared() {
        let mut db = TestDb::default();

        let text = r#"
            use foo::bar::{baz::*, qux as Alias}
        "#;

        let file = db.standalone_file(text);
        let uses: Vec<_> = db
            .expect_items::<Use>(file)
            .into_iter()
            .filter(|use_| !use_.is_synthetic_use(&db))
            .collect();
        assert_eq!(uses.len(), 2);

        let top_mod = uses[0].top_mod(&db);

        let use_ = uses[0];
        assert_eq!("foo", db.text_at(top_mod, &use_.span().path().segment(0)));
        assert_eq!("bar", db.text_at(top_mod, &use_.span().path().segment(1)));
        assert_eq!("baz", db.text_at(top_mod, &use_.span().path().segment(2)));
        assert_eq!("*", db.text_at(top_mod, &use_.span().path().segment(3)));

        let use_ = uses[1];
        assert_eq!("foo", db.text_at(top_mod, &use_.span().path().segment(0)));
        assert_eq!("bar", db.text_at(top_mod, &use_.span().path().segment(1)));
        assert_eq!("qux", db.text_at(top_mod, &use_.span().path().segment(2)));
        assert_eq!("as Alias", db.text_at(top_mod, &use_.span().alias()));
        assert_eq!("Alias", db.text_at(top_mod, &use_.span().alias().name()));
    }

    /// Regression test for #1357: the LS panicked on `SyntaxNodePtr::to_node`
    /// when resolving spans for error-recovery AST nodes in incomplete recv
    /// arms. `ResolvedOrigin::resolve` now uses `try_to_node` so that
    /// unresolvable pointers yield `None` instead of panicking.
    ///
    /// This test exercises the error-recovery code path by parsing several
    /// variations of incomplete/malformed recv blocks and resolving every
    /// reference span. While it may not reproduce the exact zero-length
    /// PathPat from the original report (which depends on mid-edit parser
    /// state), it guards against regressions if `try_to_node` is accidentally
    /// reverted back to `to_node`.
    #[test]
    fn incomplete_recv_arm_span_resolve_does_not_panic() {
        use crate::{lower::map_file_to_mod, semantic::reference::HasReferences, span::LazySpan};

        let mut db = TestDb::default();

        let cases = &[
            // Incomplete recv arm with arrow but no body
            "pub contract C { recv { Get -> u256 } }",
            // Recv arm with unknown variant (no msg type)
            "pub contract C { recv { GetGlobal -> } }",
            // Completely empty recv
            "pub contract C { recv { } }",
            // Recv arm missing everything after variant name
            "pub contract C { recv { Get } }",
            // Truncated mid-arrow
            "pub contract C { recv { Get -> } }",
            // Simulates the fe-new template mid-edit state
            r#"
use std::abi::sol
msg CounterMsg {
    #[selector = sol("increment()")]
    Increment,
    #[selector = sol("get()")]
    Get -> u256,
}
struct CounterStore { value: u256 }
pub contract Counter {
    mut store: CounterStore
    recv CounterMsg {
        Increment uses (mut store) { store.value = store.value + 1 }
        GetGlobal -> u256
        Get -> u256 uses (store) { store.value }
    }
}
            "#,
        ];

        for text in cases {
            let file = db.standalone_file(text);
            let top_mod = map_file_to_mod(&db, file);
            for &item in top_mod.all_items(&db) {
                for reference in item.references(&db) {
                    // Must not panic — should return Some(span) or None
                    let _ = reference.span().resolve(&db);
                }
            }
        }
    }
}

define_lazy_span_node!(
    LazyWithProviderSpan,
    ast::WithProvider,
    @node {
        (provider, provider, LazyTySpan),
    }
);
