// This is necessary because `salsa::tracked` structs generates a
// constructor
// that may take many arguments depending on the number of fields in the struct.
#![allow(clippy::too_many_arguments)]

use std::borrow::Cow;

use common::{
    file::File,
    ingot::{Ingot, Stage},
};
use parser::ast;

use super::{
    AttrListId, Body, CompBinOp, EffectParamListId, FuncParamListId, FuncParamName,
    GenericParamListId, HirIngot, IdentId, InlineAttr, InlineAttrErrorKind, InlineHint, KindBound,
    ManualContractRootAttr, Partial, Pat, PatId, QuoteChain, TupleTypeId, TypeBound, TypeId,
    UseAlias, WhereClauseId,
    scope_graph::{GraphOwner, ScopeGraph, ScopeId, module_items_dfs},
};
use crate::{
    HirDb,
    hir_def::{PathId, TraitRefId},
    lower,
    span::{
        DynLazySpan, HirOrigin,
        item::{
            LazyConstSpan, LazyContractSpan, LazyEnumSpan, LazyFuncSpan, LazyImplSpan,
            LazyImplTraitSpan, LazyItemSpan, LazyModSpan, LazyStaticAssertSpan, LazyStructSpan,
            LazyTopModSpan, LazyTraitSpan, LazyTraitTypeSpan, LazyTypeAliasSpan, LazyUseSpan,
            LazyVariantDefSpan,
        },
        params::LazyGenericParamListSpan,
    },
};

#[derive(
    Debug,
    Clone,
    Copy,
    PartialEq,
    Eq,
    Hash,
    PartialOrd,
    Ord,
    derive_more::From,
    derive_more::TryInto,
    salsa::SalsaValue,
)]
pub enum ItemKind<'db> {
    TopMod(TopLevelMod<'db>),
    Mod(Mod<'db>),
    Func(Func<'db>),
    Struct(Struct<'db>),
    Contract(Contract<'db>),
    Enum(Enum<'db>),
    TypeAlias(TypeAlias<'db>),
    Impl(Impl<'db>),
    Trait(Trait<'db>),
    ImplTrait(ImplTrait<'db>),
    Const(Const<'db>),
    StaticAssert(StaticAssert<'db>),
    Use(Use<'db>),
    /// Body is not an `Item`, but this makes it easier for analyzers to handle
    /// it.
    Body(Body<'db>),
}

impl<'db> ItemKind<'db> {
    pub fn span(self) -> LazyItemSpan<'db> {
        LazyItemSpan::new(self)
    }

    pub fn scope(self) -> ScopeId<'db> {
        ScopeId::from_item(self)
    }

    pub fn name(self, db: &'db dyn HirDb) -> Option<IdentId<'db>> {
        use ItemKind::*;
        match self {
            TopMod(top_mod) => Some(top_mod.name(db)),
            Mod(mod_) => mod_.name(db).to_opt(),
            Func(func_) => func_.name(db).to_opt(),
            Struct(struct_) => struct_.name(db).to_opt(),
            Contract(contract_) => contract_.name(db).to_opt(),
            Enum(enum_) => enum_.name(db).to_opt(),
            TypeAlias(alias) => alias.name(db).to_opt(),
            Trait(trait_) => trait_.name(db).to_opt(),
            Const(const_) => const_.name(db).to_opt(),
            // A named implementation's name is an item name, in its own
            // domain (`NameDomain::IMPL`).
            ImplTrait(impl_trait) => impl_trait.selection_name(db),
            Use(_) | StaticAssert(_) | Body(_) | Impl(_) => None,
        }
    }

    /// Returns attributes being applied to this item.
    pub fn attrs(self, db: &'db dyn HirDb) -> Option<AttrListId<'db>> {
        match self {
            Self::TopMod(top_mod) => top_mod.attributes(db),
            Self::Mod(mod_) => mod_.attributes(db),
            Self::Func(func) => func.attributes(db),
            Self::Struct(struct_) => struct_.attributes(db),
            Self::Contract(contract) => contract.attributes(db),
            Self::Enum(enum_) => enum_.attributes(db),
            Self::TypeAlias(alias) => alias.attributes(db),
            Self::Impl(impl_) => impl_.attributes(db),
            Self::Trait(trait_) => trait_.attributes(db),
            Self::ImplTrait(impl_trait) => impl_trait.attributes(db),
            Self::Const(const_) => const_.attributes(db),
            Self::StaticAssert(assert_) => assert_.attributes(db),
            Self::Use(use_) => use_.attributes(db),
            _ => return None,
        }
        .into()
    }

    pub fn kind_name(self) -> &'static str {
        use ItemKind::*;
        match self {
            TopMod(_) => "mod",
            Mod(_) => "mod",
            Func(_) => "fn",
            Struct(_) => "struct",
            Contract(_) => "contract",
            Enum(_) => "enum",
            TypeAlias(_) => "type",
            Trait(_) => "trait",
            Impl(_) => "impl",
            ImplTrait(_) => "impl trait",
            Const(_) => "const",
            StaticAssert(_) => "static_assert",
            Use(_) => "use",
            Body(_) => "body",
        }
    }

    pub fn name_span(self) -> Option<DynLazySpan<'db>> {
        use ItemKind::*;
        match self {
            Mod(mod_) => Some(mod_.span().name().into()),
            Func(func_) => Some(func_.span().name().into()),
            Struct(struct_) => Some(struct_.span().name().into()),
            Contract(contract_) => Some(contract_.span().name().into()),
            Enum(enum_) => Some(enum_.span().name().into()),
            TypeAlias(alias) => Some(alias.span().alias().into()),
            Trait(trait_) => Some(trait_.span().name().into()),
            Const(const_) => Some(const_.span().name().into()),
            TopMod(_) | StaticAssert(_) | Use(_) | Body(_) | Impl(_) | ImplTrait(_) => None,
        }
    }

    pub fn vis(self, db: &dyn HirDb) -> Visibility {
        use ItemKind::*;
        match self {
            TopMod(top_mod) => top_mod.vis(db),
            Mod(mod_) => mod_.vis(db),
            Func(func) => func.vis(db),
            Struct(struct_) => struct_.vis(db),
            Contract(contract) => contract.vis(db),
            Enum(enum_) => enum_.vis(db),
            TypeAlias(type_) => type_.vis(db),
            Trait(trait_) => trait_.vis(db),
            Const(const_) => const_.vis(db),
            Use(use_) => use_.vis(db),
            ImplTrait(impl_trait) => impl_trait.vis(db),
            StaticAssert(_) | Impl(_) | Body(_) => Visibility::Private,
        }
    }

    pub fn top_mod(self, db: &'db dyn HirDb) -> TopLevelMod<'db> {
        match self {
            ItemKind::TopMod(top_mod) => top_mod,
            ItemKind::Mod(mod_) => mod_.top_mod(db),
            ItemKind::Func(func) => func.top_mod(db),
            ItemKind::Struct(struct_) => struct_.top_mod(db),
            ItemKind::Contract(contract) => contract.top_mod(db),
            ItemKind::Enum(enum_) => enum_.top_mod(db),
            ItemKind::TypeAlias(type_) => type_.top_mod(db),
            ItemKind::Trait(trait_) => trait_.top_mod(db),
            ItemKind::Impl(impl_) => impl_.top_mod(db),
            ItemKind::ImplTrait(impl_trait) => impl_trait.top_mod(db),
            ItemKind::Const(const_) => const_.top_mod(db),
            ItemKind::StaticAssert(assert_) => assert_.top_mod(db),
            ItemKind::Use(use_) => use_.top_mod(db),
            ItemKind::Body(body) => body.top_mod(db),
        }
    }

    /// The graph that holds this item's scope.
    pub fn graph_owner(self, db: &'db dyn HirDb) -> GraphOwner<'db> {
        match self {
            ItemKind::TopMod(top_mod) => GraphOwner::Module(top_mod),
            ItemKind::Mod(mod_) => mod_.id(db).owner(db),
            ItemKind::Func(func) => func.id(db).owner(db),
            ItemKind::Struct(struct_) => struct_.id(db).owner(db),
            ItemKind::Contract(contract) => contract.id(db).owner(db),
            ItemKind::Enum(enum_) => enum_.id(db).owner(db),
            ItemKind::TypeAlias(alias) => alias.id(db).owner(db),
            ItemKind::Impl(impl_) => impl_.id(db).owner(db),
            ItemKind::Trait(trait_) => trait_.id(db).owner(db),
            ItemKind::ImplTrait(impl_trait) => impl_trait.id(db).owner(db),
            ItemKind::Const(const_) => const_.id(db).owner(db),
            ItemKind::StaticAssert(assert_) => assert_.id(db).owner(db),
            ItemKind::Use(use_) => use_.id(db).owner(db),
            ItemKind::Body(body) => body.graph_owner(db),
        }
    }

    pub fn is_type(self) -> bool {
        matches!(
            self,
            Self::Struct(_) | Self::Enum(_) | Self::Contract(_) | Self::TypeAlias(_)
        )
    }

    pub fn is_trait(self) -> bool {
        matches!(self, Self::Trait(_))
    }
}

impl<'db> From<GenericParamOwner<'db>> for ItemKind<'db> {
    fn from(owner: GenericParamOwner<'db>) -> Self {
        match owner {
            GenericParamOwner::Func(func) => ItemKind::Func(func),
            GenericParamOwner::Struct(struct_) => ItemKind::Struct(struct_),
            GenericParamOwner::Enum(enum_) => ItemKind::Enum(enum_),
            GenericParamOwner::TypeAlias(type_alias) => ItemKind::TypeAlias(type_alias),
            GenericParamOwner::Impl(impl_) => ItemKind::Impl(impl_),
            GenericParamOwner::Trait(trait_) => ItemKind::Trait(trait_),
            GenericParamOwner::ImplTrait(impl_trait) => ItemKind::ImplTrait(impl_trait),
        }
    }
}

impl<'db> From<WhereClauseOwner<'db>> for ItemKind<'db> {
    fn from(owner: WhereClauseOwner<'db>) -> Self {
        match owner {
            WhereClauseOwner::Func(func) => ItemKind::Func(func),
            WhereClauseOwner::Struct(struct_) => ItemKind::Struct(struct_),
            WhereClauseOwner::Enum(enum_) => ItemKind::Enum(enum_),
            WhereClauseOwner::Impl(impl_) => ItemKind::Impl(impl_),
            WhereClauseOwner::Trait(trait_) => ItemKind::Trait(trait_),
            WhereClauseOwner::ImplTrait(impl_trait) => ItemKind::ImplTrait(impl_trait),
        }
    }
}

#[derive(
    Debug,
    Clone,
    Copy,
    PartialEq,
    Eq,
    Hash,
    PartialOrd,
    Ord,
    derive_more::From,
    salsa::Supertype,
    salsa::SalsaValue,
)]
pub enum GenericParamOwner<'db> {
    Func(Func<'db>),
    Struct(Struct<'db>),
    Enum(Enum<'db>),
    TypeAlias(TypeAlias<'db>),
    Impl(Impl<'db>),
    Trait(Trait<'db>),
    ImplTrait(ImplTrait<'db>),
}

impl<'db> GenericParamOwner<'db> {
    pub fn top_mod(self, db: &'db dyn HirDb) -> TopLevelMod<'db> {
        ItemKind::from(self).top_mod(db)
    }

    pub(in crate::core) fn params_list(self, db: &'db dyn HirDb) -> GenericParamListId<'db> {
        match self {
            GenericParamOwner::Func(func) => func.generic_params(db),
            GenericParamOwner::Struct(struct_) => struct_.generic_params(db),
            GenericParamOwner::Enum(enum_) => enum_.generic_params(db),
            GenericParamOwner::TypeAlias(type_alias) => type_alias.generic_params(db),
            GenericParamOwner::Impl(impl_) => impl_.generic_params(db),
            GenericParamOwner::Trait(trait_) => trait_.generic_params(db),
            GenericParamOwner::ImplTrait(impl_trait) => impl_trait.generic_params(db),
        }
    }

    pub fn name(self, db: &'db dyn HirDb) -> Option<IdentId<'db>> {
        match self {
            GenericParamOwner::Func(func) => func.name(db).to_opt(),
            GenericParamOwner::Struct(struct_) => struct_.name(db).to_opt(),
            GenericParamOwner::Enum(enum_) => enum_.name(db).to_opt(),
            GenericParamOwner::TypeAlias(type_alias) => type_alias.name(db).to_opt(),
            GenericParamOwner::Impl(_) => None,
            GenericParamOwner::Trait(trait_) => trait_.name(db).to_opt(),
            GenericParamOwner::ImplTrait(_) => None,
        }
    }

    pub fn kind_name(self) -> &'static str {
        match self {
            GenericParamOwner::Func(_) => "fn",
            GenericParamOwner::Struct(_) => "struct",
            GenericParamOwner::Enum(_) => "enum",
            GenericParamOwner::TypeAlias(_) => "type",
            GenericParamOwner::Impl(_) => "impl",
            GenericParamOwner::Trait(_) => "trait",
            GenericParamOwner::ImplTrait(_) => "impl trait",
        }
    }

    pub(in crate::core) fn params_span(self) -> LazyGenericParamListSpan<'db> {
        match self {
            GenericParamOwner::Func(func) => func.span().generic_params(),
            GenericParamOwner::Struct(struct_) => struct_.span().generic_params(),
            GenericParamOwner::Enum(enum_) => enum_.span().generic_params(),
            GenericParamOwner::TypeAlias(type_alias) => type_alias.span().generic_params(),
            GenericParamOwner::Impl(impl_) => impl_.span().generic_params(),
            GenericParamOwner::Trait(trait_) => trait_.span().generic_params(),
            GenericParamOwner::ImplTrait(impl_trait) => impl_trait.span().generic_params(),
        }
    }

    pub fn scope(self) -> ScopeId<'db> {
        ItemKind::from(self).scope()
    }

    pub fn from_item_opt(item: ItemKind<'db>) -> Option<Self> {
        match item {
            ItemKind::Func(func) => Some(GenericParamOwner::Func(func)),
            ItemKind::Struct(struct_) => Some(GenericParamOwner::Struct(struct_)),
            ItemKind::Enum(enum_) => Some(GenericParamOwner::Enum(enum_)),
            ItemKind::TypeAlias(type_alias) => Some(GenericParamOwner::TypeAlias(type_alias)),
            ItemKind::Impl(impl_) => Some(GenericParamOwner::Impl(impl_)),
            ItemKind::Trait(trait_) => Some(GenericParamOwner::Trait(trait_)),
            ItemKind::ImplTrait(impl_trait) => Some(GenericParamOwner::ImplTrait(impl_trait)),
            _ => None,
        }
    }

    pub fn parent(self, db: &'db dyn HirDb) -> Option<Self> {
        let mut scope = self.scope().parent(db)?;
        if matches!(self, Self::ImplTrait(implementation) if implementation.selection_name(db).is_some())
        {
            while !matches!(scope, ScopeId::Item(item) if Self::from_item_opt(item).is_some()) {
                scope = scope.parent(db)?;
            }
        }
        let ScopeId::Item(item) = scope else {
            return None;
        };

        match item {
            ItemKind::Func(func) => Some(GenericParamOwner::Func(func)),
            ItemKind::Struct(struct_) => Some(GenericParamOwner::Struct(struct_)),
            ItemKind::Enum(enum_) => Some(GenericParamOwner::Enum(enum_)),
            ItemKind::TypeAlias(type_alias) => Some(GenericParamOwner::TypeAlias(type_alias)),
            ItemKind::Impl(impl_) => Some(GenericParamOwner::Impl(impl_)),
            ItemKind::Trait(trait_) => Some(GenericParamOwner::Trait(trait_)),
            ItemKind::ImplTrait(impl_trait) => Some(GenericParamOwner::ImplTrait(impl_trait)),
            _ => None,
        }
    }

    pub fn where_clause_owner(self) -> Option<WhereClauseOwner<'db>> {
        let item = ItemKind::from(self);
        WhereClauseOwner::from_item_opt(item)
    }
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash, derive_more::From, salsa::SalsaValue)]
pub enum CallableDef<'db> {
    Func(Func<'db>),
    VariantCtor(EnumVariant<'db>),
    /// The constructor of a tuple struct, e.g. `Month` in `Month(10)`.
    StructCtor(Struct<'db>),
}

#[derive(
    Debug, Clone, Copy, PartialEq, Eq, Hash, PartialOrd, Ord, derive_more::From, salsa::SalsaValue,
)]
pub enum WhereClauseOwner<'db> {
    Func(Func<'db>),
    Struct(Struct<'db>),
    Enum(Enum<'db>),
    Impl(Impl<'db>),
    Trait(Trait<'db>),
    ImplTrait(ImplTrait<'db>),
}

impl<'db> WhereClauseOwner<'db> {
    pub fn top_mod(self, db: &'db dyn HirDb) -> TopLevelMod<'db> {
        ItemKind::from(self).top_mod(db)
    }

    pub(crate) fn where_clause(self, db: &'db dyn HirDb) -> WhereClauseId<'db> {
        match self {
            Self::Func(func) => func.where_clause(db),
            Self::Struct(struct_) => struct_.where_clause(db),
            Self::Enum(enum_) => enum_.where_clause(db),
            Self::Impl(impl_) => impl_.where_clause(db),
            Self::Trait(trait_) => trait_.where_clause(db),
            Self::ImplTrait(impl_trait) => impl_trait.where_clause(db),
        }
    }

    // pub(in crate::core) fn where_clause_span(self) -> LazyWhereClauseSpan<'db> {
    //     match self {
    //         Self::Func(func) => func.span().where_clause(),
    //         Self::Struct(struct_) => struct_.span().where_clause(),
    //         Self::Enum(enum_) => enum_.span().where_clause(),
    //         Self::Impl(impl_) => impl_.span().where_clause(),
    //         Self::Trait(trait_) => trait_.span().where_clause(),
    //         Self::ImplTrait(impl_trait) => impl_trait.span().where_clause(),
    //     }
    // }

    pub fn scope(self) -> ScopeId<'db> {
        ItemKind::from(self).scope()
    }

    pub fn from_item_opt(item: ItemKind<'db>) -> Option<Self> {
        match item {
            ItemKind::Func(func) => Some(Self::Func(func)),
            ItemKind::Struct(struct_) => Some(Self::Struct(struct_)),
            ItemKind::Enum(enum_) => Some(Self::Enum(enum_)),
            ItemKind::Impl(impl_) => Some(Self::Impl(impl_)),
            ItemKind::Trait(trait_) => Some(Self::Trait(trait_)),
            ItemKind::ImplTrait(impl_trait) => Some(Self::ImplTrait(impl_trait)),
            _ => None,
        }
    }
}

/// Every item with a `where` clause declares generic parameters.
impl<'db> From<WhereClauseOwner<'db>> for GenericParamOwner<'db> {
    fn from(owner: WhereClauseOwner<'db>) -> Self {
        match owner {
            WhereClauseOwner::Func(func) => Self::Func(func),
            WhereClauseOwner::Struct(struct_) => Self::Struct(struct_),
            WhereClauseOwner::Enum(enum_) => Self::Enum(enum_),
            WhereClauseOwner::Impl(impl_) => Self::Impl(impl_),
            WhereClauseOwner::Trait(trait_) => Self::Trait(trait_),
            WhereClauseOwner::ImplTrait(impl_trait) => Self::ImplTrait(impl_trait),
        }
    }
}

#[salsa::tracked]
#[derive(Debug, PartialOrd, Ord)]
pub struct TopLevelMod<'db> {
    // No #[id] here, because `TopLevelMod` is always unique to a `InputFile` that is an argument
    // of `module_scope_graph`.
    #[returns(copy)]
    pub name: IdentId<'db>,
    /// The file of the module. A `File` names no stage: mapping it back to a
    /// module with `map_file_to_mod` gives the `Prepared` one.
    #[returns(copy)]
    pub file: File,
    /// The stage of the ingot this module belongs to.
    #[returns(copy)]
    pub stage: Stage,
}

#[salsa::tracked]
impl<'db> TopLevelMod<'db> {
    pub fn span(self) -> LazyTopModSpan<'db> {
        LazyTopModSpan::new(self)
    }
    pub fn ingot(self, db: &'db dyn HirDb) -> Ingot<'db> {
        self.file(db)
            .containing_ingot(db)
            .expect("top level mod should have an ingot")
            .with_stage(db, self.stage(db))
    }

    pub fn lazy_span(self) -> LazyTopModSpan<'db> {
        LazyTopModSpan::new(self)
    }

    pub fn attributes(self, db: &'db dyn HirDb) -> AttrListId<'db> {
        lower::top_mod_attributes_impl(db, self)
    }

    pub fn scope(self) -> ScopeId<'db> {
        ScopeId::from_item(self.into())
    }

    pub fn scope_graph(self, db: &'db dyn HirDb) -> &'db ScopeGraph<'db> {
        lower::linked_scope_graph(db, self)
    }

    /// Returns the child top level modules of `self`.
    pub fn child_top_mods(
        self,
        db: &'db dyn HirDb,
    ) -> impl Iterator<Item = TopLevelMod<'db>> + 'db {
        let module_tree = self.ingot(db).module_tree(db);
        // Error is logged by tree_node() if module not found
        module_tree.children(self)
    }

    /// Returns the top level children of this module.
    /// If you need all the children, use
    /// [`children_nested`](Self::children_nested) instead.
    pub fn children_non_nested(
        self,
        db: &'db dyn HirDb,
    ) -> impl Iterator<Item = ItemKind<'db>> + 'db {
        let s_graph = self.scope_graph(db);
        let scope = ScopeId::from_item(self.into());
        s_graph.child_items(scope)
    }

    /// The module's executable entry, its `pub fn main()` when it is its
    /// ingot's root module.
    pub fn main_entry(self, db: &'db dyn HirDb) -> Option<Func<'db>> {
        self.children_non_nested(db).find_map(|item| match item {
            ItemKind::Func(func) if func.is_main_entry(db) => Some(func),
            _ => None,
        })
    }

    /// Returns all the children of this module, including nested items and
    /// every body.
    pub fn children_nested(self, db: &'db dyn HirDb) -> impl Iterator<Item = ItemKind<'db>> + 'db {
        self.all_items(db).iter().copied()
    }

    pub fn parent(self, db: &'db dyn HirDb) -> Option<TopLevelMod<'db>> {
        let module_tree = self.ingot(db).module_tree(db);
        // Error is logged by tree_node() if module not found
        module_tree.parent(self)
    }

    pub fn vis(self, _db: &dyn HirDb) -> Visibility {
        // We don't have a way to specify visibility of a top level module.
        // Please change here if we introduce it.
        Visibility::Public
    }

    /// Returns all items in the top level module including ones in nested
    /// modules, and every body, in depth-first order. This lowers each
    /// function body that is lowered on demand.
    #[salsa::tracked]
    pub fn all_items(self, db: &'db dyn HirDb) -> Vec<ItemKind<'db>> {
        let mut items = Vec::new();
        for item in module_items_dfs(db, self) {
            items.push(item);
            if let ItemKind::Func(func) = item
                && let Some(graph) = lower::func_body_graph_impl(db, func)
            {
                items.extend(graph.items_dfs());
            }
        }
        items
    }

    /// Returns all structs in the top level module including ones in nested
    /// modules.
    #[salsa::tracked]
    pub fn all_structs(self, db: &'db dyn HirDb) -> Vec<Struct<'db>> {
        module_items_dfs(db, self)
            .filter_map(|item| match item {
                ItemKind::Struct(struct_) => Some(struct_),
                _ => None,
            })
            .collect()
    }

    /// Returns all enums in the top level module including ones in nested
    /// modules.
    #[salsa::tracked]
    pub fn all_enums(self, db: &'db dyn HirDb) -> Vec<Enum<'db>> {
        module_items_dfs(db, self)
            .filter_map(|item| match item {
                ItemKind::Enum(enum_) => Some(enum_),
                _ => None,
            })
            .collect()
    }

    /// Returns all contracts in the top level module including ones in nested
    /// modules.
    #[salsa::tracked]
    pub fn all_contracts(self, db: &'db dyn HirDb) -> Vec<Contract<'db>> {
        module_items_dfs(db, self)
            .filter_map(|item| match item {
                ItemKind::Contract(contract) => Some(contract),
                _ => None,
            })
            .collect()
    }

    /// Returns all type aliases in the top level module including ones in
    /// nested modules.
    #[salsa::tracked]
    pub fn all_type_aliases(self, db: &'db dyn HirDb) -> Vec<TypeAlias<'db>> {
        module_items_dfs(db, self)
            .filter_map(|item| match item {
                ItemKind::TypeAlias(alias) => Some(alias),
                _ => None,
            })
            .collect()
    }

    /// Returns all traits in the top level module including ones in nested
    /// modules.
    #[salsa::tracked]
    pub fn all_traits(self, db: &'db dyn HirDb) -> Vec<Trait<'db>> {
        module_items_dfs(db, self)
            .filter_map(|item| match item {
                ItemKind::Trait(trait_) => Some(trait_),
                _ => None,
            })
            .collect()
    }

    #[salsa::tracked]
    pub fn all_funcs(self, db: &'db dyn HirDb) -> Vec<Func<'db>> {
        module_items_dfs(db, self)
            .filter_map(|item| match item {
                ItemKind::Func(func_) => Some(func_),
                _ => None,
            })
            .collect()
    }

    /// Returns all traits in the top level module including ones in nested
    /// modules.
    #[salsa::tracked]
    pub fn all_impl_traits(self, db: &'db dyn HirDb) -> Vec<ImplTrait<'db>> {
        module_items_dfs(db, self)
            .filter_map(|item| match item {
                ItemKind::ImplTrait(impl_trait) => Some(impl_trait),
                _ => None,
            })
            .collect()
    }

    /// Returns all impls in the top level module including ones in nested
    /// modules.
    #[salsa::tracked]
    pub fn all_impls(self, db: &'db dyn HirDb) -> Vec<Impl<'db>> {
        module_items_dfs(db, self)
            .filter_map(|item| match item {
                ItemKind::Impl(impl_) => Some(impl_),
                _ => None,
            })
            .collect()
    }

    /// Returns all mods in the top level module including ones in nested
    /// modules.
    #[salsa::tracked]
    pub fn all_mods(self, db: &'db dyn HirDb) -> Vec<Mod<'db>> {
        module_items_dfs(db, self)
            .filter_map(|item| match item {
                ItemKind::Mod(mod_) => Some(mod_),
                _ => None,
            })
            .collect()
    }

    #[salsa::tracked]
    pub fn all_static_asserts(self, db: &'db dyn HirDb) -> Vec<StaticAssert<'db>> {
        module_items_dfs(db, self)
            .filter_map(|item| match item {
                ItemKind::StaticAssert(assert_) => Some(assert_),
                _ => None,
            })
            .collect()
    }
}

#[salsa::tracked]
#[derive(Debug, PartialOrd, Ord)]
pub struct Mod<'db> {
    #[returns(copy)]
    id: TrackedItemId<'db>,

    #[returns(copy)]
    pub name: Partial<IdentId<'db>>,
    #[returns(copy)]
    pub(in crate::core) attributes: AttrListId<'db>,
    #[returns(copy)]
    pub vis: Visibility,

    #[returns(copy)]
    pub top_mod: TopLevelMod<'db>,

    pub(crate) origin: HirOrigin<ast::Mod>,
}
impl<'db> Mod<'db> {
    pub fn span(self) -> LazyModSpan<'db> {
        LazyModSpan::new(self)
    }

    pub fn scope(self) -> ScopeId<'db> {
        ScopeId::from_item(self.into())
    }

    pub fn children_non_nested(
        self,
        db: &'db dyn HirDb,
    ) -> impl Iterator<Item = ItemKind<'db>> + 'db {
        let scope = ScopeId::from_item(self.into());
        let s_graph = scope.scope_graph(db);
        s_graph.child_items(scope)
    }
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash, salsa::SalsaValue)]
pub struct FuncModifiers {
    pub vis: Visibility,
    pub is_unsafe: bool,
    pub is_const: bool,
    pub is_extern: bool,
    /// Whether the function is an `extern` C variadic function, whose
    /// parameters end in `...`.
    pub is_variadic: bool,
}

#[salsa::tracked]
#[derive(Debug, PartialOrd, Ord)]
pub struct Func<'db> {
    #[returns(copy)]
    pub(in crate::core) id: TrackedItemId<'db>,

    #[returns(copy)]
    pub name: Partial<IdentId<'db>>,
    #[returns(copy)]
    pub(in crate::core) attributes: AttrListId<'db>,
    #[returns(copy)]
    pub(in crate::core) generic_params: GenericParamListId<'db>,
    #[returns(copy)]
    pub(in crate::core) where_clause: WhereClauseId<'db>,
    #[returns(copy)]
    pub(in crate::core) params_list: Partial<FuncParamListId<'db>>,
    #[returns(copy)]
    pub(crate) declared_effects: EffectParamListId<'db>,
    #[returns(copy)]
    pub(in crate::core) ret_type_ref: Option<TypeId<'db>>,
    #[returns(copy)]
    pub(in crate::core) modifiers: FuncModifiers,
    /// The body when it is lowered with the module: a generated body, or one
    /// that declares items. Other bodies are lowered on demand.
    #[returns(copy)]
    pub(in crate::core) eager_body: Option<Body<'db>>,
    #[returns(copy)]
    pub top_mod: TopLevelMod<'db>,

    pub origin: HirOrigin<ast::Func>,
}

impl<'db> Func<'db> {
    pub fn span(self) -> LazyFuncSpan<'db> {
        LazyFuncSpan::new(self)
    }

    /// Returns the body, lowering it on first use unless it was lowered with
    /// the module.
    pub fn body(self, db: &'db dyn HirDb) -> Option<Body<'db>> {
        self.eager_body(db)
            .or_else(|| lower::func_body_graph_impl(db, self).as_ref()?.root.body())
    }

    pub fn scope(self) -> ScopeId<'db> {
        ScopeId::from_item(self.into())
    }

    pub fn vis(self, db: &dyn HirDb) -> Visibility {
        self.modifiers(db).vis
    }

    pub fn is_unsafe(self, db: &dyn HirDb) -> bool {
        self.modifiers(db).is_unsafe
    }

    pub fn is_const(self, db: &dyn HirDb) -> bool {
        self.modifiers(db).is_const
    }

    /// Whether the function declares binders of its own, apart from those of
    /// its enclosing implementation or trait.
    pub fn declares_generic_params(self, db: &'db dyn HirDb) -> bool {
        !self.generic_params(db).data(db).is_empty()
    }

    pub fn is_must_use(self, db: &'db dyn HirDb) -> bool {
        self.attributes(db).is_must_use(db)
    }

    /// A `#[view]` type is only ever reached through accesses: it admits no
    /// `own` parameter and no `mut` yield.
    pub fn is_view(self, db: &'db dyn HirDb) -> bool {
        self.attributes(db).has_marker_attr(db, "view")
    }

    /// A `#[raw_place]` projection yields a place computed from its inputs
    /// with nothing to resume: no code after its yield and no access of its
    /// own kept open there, so an unsafe split may take its call as a
    /// component.
    pub fn is_raw_place(self, db: &'db dyn HirDb) -> bool {
        self.attributes(db).has_marker_attr(db, "raw_place")
    }

    /// A `#[cold]` function is rarely called. It is not inlined into a caller
    /// that is not cold, unless it is `#[inline(always)]`, and native code
    /// lays out the paths that call it after the others.
    pub fn is_cold(self, db: &'db dyn HirDb) -> bool {
        self.attributes(db).has_marker_attr(db, "cold")
    }

    /// A free `#[unsafe(export)]` function, which a native object defines under its
    /// own name for C callers and a WebAssembly module exports under it to its
    /// host. Elsewhere the attribute is an error.
    pub fn is_exported(self, db: &'db dyn HirDb) -> bool {
        !self.is_extern(db)
            && !self.is_associated_func(db)
            && self.attributes(db).has_marker_attr(db, "export")
    }

    /// A `#[test]` function, which `fe test` enters with the target's root
    /// effect.
    pub fn is_test(self, db: &'db dyn HirDb) -> bool {
        self.attributes(db).has_attr(db, "test")
    }

    /// The ingot's executable entry: a `pub fn main` without parameters
    /// directly in the ingot's root module, which a build enters with the
    /// target's root effect. Any other `main` is an ordinary function.
    pub fn is_main_entry(self, db: &'db dyn HirDb) -> bool {
        self.vis(db).is_pub()
            && !self.is_extern(db)
            && !self.is_test(db)
            && self
                .name(db)
                .to_opt()
                .is_some_and(|name| name.data(db) == "main")
            && self.params(db).next().is_none()
            && matches!(
                self.scope().parent_item(db),
                Some(ItemKind::TopMod(top_mod)) if top_mod == top_mod.ingot(db).root_mod(db)
            )
    }

    fn inline_attr(self, db: &'db dyn HirDb) -> Option<InlineAttr> {
        self.attributes(db).inline_attr(db)
    }

    pub fn inline_hint(self, db: &'db dyn HirDb) -> Option<InlineHint> {
        match self.inline_attr(db) {
            Some(InlineAttr::Hint(hint)) => Some(hint),
            Some(InlineAttr::Error(_)) | None => None,
        }
    }

    pub fn inline_attr_error(self, db: &'db dyn HirDb) -> Option<InlineAttrErrorKind> {
        match self.inline_attr(db) {
            Some(InlineAttr::Error(kind)) => Some(kind),
            Some(InlineAttr::Hint(_)) | None => None,
        }
    }

    pub fn manual_contract_root_attr(
        self,
        db: &'db dyn HirDb,
    ) -> Option<ManualContractRootAttr<'db>> {
        let attr = self.attributes(db).manual_contract_root_attr(db)?;
        if matches!(attr, ManualContractRootAttr::Error(_)) {
            return Some(attr);
        }
        if self.is_method(db)
            || self.is_associated_func(db)
            || self.is_extern(db)
            || self.params(db).next().is_some()
            || !self.generic_params(db).data(db).is_empty()
        {
            return Some(ManualContractRootAttr::Error(
                crate::hir_def::ManualContractRootAttrError::WrongTarget,
            ));
        }
        Some(attr)
    }

    pub fn is_extern(self, db: &dyn HirDb) -> bool {
        self.modifiers(db).is_extern
    }

    /// Whether the function is an `extern` C variadic function: a call
    /// passes its parameters, then any number of extra arguments, which no
    /// parameter stands for.
    pub fn is_variadic(self, db: &dyn HirDb) -> bool {
        self.modifiers(db).is_variadic
    }

    pub fn is_method(self, db: &dyn HirDb) -> bool {
        let Some(params) = self.params_list(db).to_opt() else {
            return false;
        };

        let Some(first_param) = params.data(db).first() else {
            return false;
        };

        first_param.is_self_param(db)
    }

    /// Returns `true` if the function is method or associated functions.
    pub fn is_associated_func(self, db: &dyn HirDb) -> bool {
        let item = match self.scope().parent(db) {
            Some(ScopeId::Item(item)) => item,
            _ => return false,
        };

        matches!(
            item,
            ItemKind::Trait(_) | ItemKind::Impl(_) | ItemKind::ImplTrait(_)
        )
    }

    /// Whether the function is a free function or belongs to an inherent
    /// `impl`, rather than to a trait or a trait impl.
    pub fn is_free_or_inherent(self, db: &dyn HirDb) -> bool {
        !self.is_associated_func(db)
            || matches!(self.scope().parent_item(db), Some(ItemKind::Impl(_)))
    }

    pub fn param_label(self, db: &'db dyn HirDb, idx: usize) -> Option<IdentId<'db>> {
        self.params_list(db)
            .to_opt()?
            .data(db)
            .get(idx)?
            .label_eagerly()
    }

    pub fn param_label_or_name(self, db: &'db dyn HirDb, idx: usize) -> Option<FuncParamName<'db>> {
        let param = self.params_list(db).to_opt()?.data(db).get(idx)?;
        // A spread's parameters have no labels.
        if param.is_label_suppressed || param.is_spread() {
            Some(FuncParamName::Underscore)
        } else {
            param.name.to_opt()
        }
    }

    /// View as a callable definition (if named).
    pub fn as_callable(self, db: &'db dyn HirDb) -> Option<CallableDef<'db>> {
        self.name(db).to_opt()?;
        Some(CallableDef::Func(self))
    }

    // Function semantic helpers live in `crate::semantic`.
}

#[salsa::tracked]
#[derive(Debug, PartialOrd, Ord)]
pub struct Struct<'db> {
    #[returns(copy)]
    id: TrackedItemId<'db>,

    #[returns(copy)]
    pub name: Partial<IdentId<'db>>,
    #[returns(copy)]
    pub(in crate::core) attributes: AttrListId<'db>,
    #[returns(copy)]
    pub vis: Visibility,
    #[returns(copy)]
    pub(in crate::core) generic_params: GenericParamListId<'db>,
    #[returns(copy)]
    pub(in crate::core) where_clause: WhereClauseId<'db>,
    #[returns(copy)]
    pub(in crate::core) fields: FieldDefListId<'db>,
    /// `true` for a tuple struct such as `struct Month(pub u8)`, whose fields
    /// are named `0`, `1`, ... by position.
    #[returns(copy)]
    pub is_tuple: bool,
    #[returns(copy)]
    pub top_mod: TopLevelMod<'db>,

    pub(crate) origin: HirOrigin<ast::Struct>,
}

impl<'db> Struct<'db> {
    pub fn span(self) -> LazyStructSpan<'db> {
        LazyStructSpan::new(self)
    }

    pub fn scope(self) -> ScopeId<'db> {
        ScopeId::from_item(self.into())
    }

    pub fn hir_fields(self, db: &'db dyn HirDb) -> FieldDefListId<'db> {
        self.fields(db)
    }

    pub fn is_must_use(self, db: &'db dyn HirDb) -> bool {
        self.attributes(db).is_must_use(db)
    }

    /// A `#[view]` type is only ever reached through accesses: it admits no
    /// `own` parameter and no `mut` yield.
    pub fn is_view(self, db: &'db dyn HirDb) -> bool {
        self.attributes(db).has_marker_attr(db, "view")
    }

    /// Returns the human readable string of the expected struct initializer.
    /// ## Example
    /// When `S` is a struct defined as below:
    /// ```fe
    /// struct S {
    ///    x: u64,
    ///    y: i32,
    /// }
    /// ```
    /// Then this method returns ` { x, y }`. For a tuple struct
    /// `struct P(u64, i32)` it returns `(_, _)`.
    pub fn format_initializer_args(self, db: &dyn HirDb) -> String {
        let fields = self.fields(db);
        if self.is_tuple(db) {
            let args = vec!["_"; fields.data(db).len()].join(", ");
            return format!("({args})");
        }
        fields.format_initializer_args(db)
    }
}

#[salsa::tracked]
#[derive(Debug, PartialOrd, Ord)]
pub struct Contract<'db> {
    #[returns(copy)]
    id: TrackedItemId<'db>,

    #[returns(copy)]
    pub name: Partial<IdentId<'db>>,
    #[returns(copy)]
    pub(in crate::core) attributes: AttrListId<'db>,
    #[returns(copy)]
    pub vis: Visibility,
    #[returns(copy)]
    pub(in crate::core) hir_fields: FieldDefListId<'db>,
    /// `uses` clause attached to the contract header
    #[returns(copy)]
    pub effects: EffectParamListId<'db>,
    /// Optional init block owned by the contract.
    #[returns(copy)]
    pub init: Option<ContractInit<'db>>,
    /// Receive handlers declared in the contract
    #[returns(copy)]
    pub recvs: ContractRecvListId<'db>,
    #[returns(copy)]
    pub top_mod: TopLevelMod<'db>,

    pub(crate) origin: HirOrigin<ast::Contract>,
}

impl<'db> Contract<'db> {
    pub fn span(self) -> LazyContractSpan<'db> {
        LazyContractSpan::new(self)
    }

    pub fn scope(self) -> ScopeId<'db> {
        ScopeId::from_item(self.into())
    }

    pub fn recv_arm(
        self,
        db: &'db dyn HirDb,
        recv_idx: usize,
        arm_idx: usize,
    ) -> Option<ContractRecvArm<'db>> {
        self.recvs(db)
            .data(db)
            .get(recv_idx)?
            .arms
            .data(db)
            .get(arm_idx)
            .copied()
    }
}

/// Contract-owned init block.
#[salsa::tracked]
#[derive(Debug)]
pub struct ContractInit<'db> {
    #[returns(copy)]
    id: TrackedItemId<'db>,

    #[returns(copy)]
    pub attributes: AttrListId<'db>,
    #[returns(copy)]
    pub params: FuncParamListId<'db>,
    #[returns(copy)]
    pub effects: EffectParamListId<'db>,
    #[returns(copy)]
    pub body: Body<'db>,
    #[returns(copy)]
    pub top_mod: TopLevelMod<'db>,

    pub(crate) origin: HirOrigin<ast::ContractInit>,
}

impl<'db> ContractInit<'db> {
    /// Returns `true` if this init block is marked `#[payable]`.
    pub fn is_payable(self, db: &'db dyn HirDb) -> bool {
        self.attributes(db).has_marker_attr(db, "payable")
    }
}

#[salsa::interned]
#[derive(Debug)]
pub struct ContractRecvListId<'db> {
    pub data: Vec<ContractRecv<'db>>,
}

#[derive(Debug, Clone, PartialEq, Eq, Hash, salsa::SalsaValue)]
pub struct ContractRecv<'db> {
    pub msg_path: Option<PathId<'db>>,
    pub arms: ContractRecvArmListId<'db>,
}

#[salsa::interned]
#[derive(Debug)]
pub struct ContractRecvArmListId<'db> {
    pub data: Vec<ContractRecvArm<'db>>,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash, salsa::SalsaValue)]
pub struct ContractRecvArm<'db> {
    pub pat: PatId,
    pub ret_ty: Option<TypeId<'db>>,
    pub effects: EffectParamListId<'db>,
    pub body: Body<'db>,
    pub attributes: AttrListId<'db>,
}

impl<'db> ContractRecvArm<'db> {
    /// Returns the path from the arm's pattern, if it has one.
    ///
    /// This extracts the path from patterns like `Foo::Bar`, `Foo::Bar(..)`,
    /// or `Foo::Bar { .. }`.
    pub fn variant_path(&self, db: &'db dyn HirDb) -> Option<PathId<'db>> {
        let Partial::Present(pat) = self.pat.data(db, self.body) else {
            return None;
        };

        match pat {
            Pat::Path(Partial::Present(path), ..)
            | Pat::PathTuple(Partial::Present(path), ..)
            | Pat::Record(Partial::Present(path), ..) => Some(*path),
            _ => None,
        }
    }

    pub fn is_fallback(&self, db: &'db dyn HirDb) -> bool {
        matches!(
            self.pat.data(db, self.body),
            Partial::Present(Pat::WildCard)
        )
    }

    /// Returns `true` if this recv arm is marked `#[payable]`.
    pub fn is_payable(&self, db: &'db dyn HirDb) -> bool {
        self.attributes.has_marker_attr(db, "payable")
    }
}

#[salsa::tracked]
#[derive(Debug, PartialOrd, Ord)]
pub struct Enum<'db> {
    #[returns(copy)]
    id: TrackedItemId<'db>,

    #[returns(copy)]
    pub name: Partial<IdentId<'db>>,
    #[returns(copy)]
    pub(in crate::core) attributes: AttrListId<'db>,
    #[returns(copy)]
    pub vis: Visibility,
    #[returns(copy)]
    pub(in crate::core) generic_params: GenericParamListId<'db>,
    #[returns(copy)]
    pub(in crate::core) where_clause: WhereClauseId<'db>,
    #[returns(copy)]
    pub(in crate::core) variants_list: VariantDefListId<'db>,
    #[returns(copy)]
    pub top_mod: TopLevelMod<'db>,

    pub(crate) origin: HirOrigin<ast::Enum>,
}

impl<'db> Enum<'db> {
    pub fn span(self) -> LazyEnumSpan<'db> {
        LazyEnumSpan::new(self)
    }

    pub fn variant_span(self, idx: usize) -> LazyVariantDefSpan<'db> {
        self.span().variants().variant(idx)
    }

    pub fn scope(self) -> ScopeId<'db> {
        ScopeId::from_item(self.into())
    }

    pub fn is_must_use(self, db: &'db dyn HirDb) -> bool {
        self.attributes(db).is_must_use(db)
    }

    /// A `#[view]` type is only ever reached through accesses: it admits no
    /// `own` parameter and no `mut` yield.
    pub fn is_view(self, db: &'db dyn HirDb) -> bool {
        self.attributes(db).has_marker_attr(db, "view")
    }
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Hash, salsa::SalsaValue)]
pub struct EnumVariant<'db> {
    pub enum_: Enum<'db>,
    pub idx: u16,
}

impl<'db> EnumVariant<'db> {
    pub fn new(enum_: Enum<'db>, idx: usize) -> Self {
        Self {
            enum_,
            idx: idx as u16,
        }
    }
    pub(in crate::core) fn def(self, db: &'db dyn HirDb) -> &'db VariantDef<'db> {
        &self.enum_.variants_list(db).data(db)[self.idx as usize]
    }

    pub fn kind(self, db: &'db dyn HirDb) -> VariantKind<'db> {
        self.def(db).kind
    }

    pub fn name(self, db: &'db dyn HirDb) -> Option<&'db str> {
        Some(self.def(db).name.to_opt()?.data(db))
    }

    pub fn ident(self, db: &'db dyn HirDb) -> Option<IdentId<'db>> {
        self.def(db).name.to_opt()
    }

    pub fn scope(self) -> ScopeId<'db> {
        ScopeId::Variant(self)
    }

    pub fn span(self) -> LazyVariantDefSpan<'db> {
        self.enum_.variant_span(self.idx as usize)
    }

    /// Returns the human readable initializer args string for this variant
    /// (delegates to the underlying VariantDef helper).
    pub fn format_initializer_args(&self, db: &dyn HirDb) -> String {
        self.def(db).format_initializer_args(db)
    }
}

#[salsa::tracked]
#[derive(Debug, PartialOrd, Ord)]
pub struct TypeAlias<'db> {
    #[returns(copy)]
    id: TrackedItemId<'db>,

    #[returns(copy)]
    pub name: Partial<IdentId<'db>>,
    #[returns(copy)]
    pub(in crate::core) attributes: AttrListId<'db>,
    #[returns(copy)]
    pub vis: Visibility,
    #[returns(copy)]
    pub(in crate::core) generic_params: GenericParamListId<'db>,
    #[returns(copy)]
    pub(in crate::core) type_ref: Partial<TypeId<'db>>,
    #[returns(copy)]
    pub top_mod: TopLevelMod<'db>,

    pub(crate) origin: HirOrigin<ast::TypeAlias>,
}

impl<'db> TypeAlias<'db> {
    pub fn span(self) -> LazyTypeAliasSpan<'db> {
        LazyTypeAliasSpan::new(self)
    }

    pub fn scope(self) -> ScopeId<'db> {
        ScopeId::from_item(self.into())
    }

    // raw type_ref access kept; shim exposes public ___tmp method.
}

#[salsa::tracked]
#[derive(Debug, PartialOrd, Ord)]
pub struct Impl<'db> {
    #[returns(copy)]
    id: TrackedItemId<'db>,

    #[returns(copy)]
    pub(in crate::core) type_ref: super::Partial<TypeId<'db>>,
    #[returns(copy)]
    pub(in crate::core) attributes: AttrListId<'db>,
    #[returns(copy)]
    pub(in crate::core) generic_params: GenericParamListId<'db>,
    #[returns(copy)]
    pub(in crate::core) where_clause: WhereClauseId<'db>,
    /// The constants written in the implementation, not those of its provider;
    /// see [`Impl::consts`].
    pub(in crate::core) authored_consts: Vec<AssocConstDef<'db>>,
    /// `impl S with (P)`: the provider path written in the header.
    #[returns(copy)]
    pub derive_provider: Option<PathId<'db>>,
    #[returns(copy)]
    pub top_mod: TopLevelMod<'db>,

    pub(crate) origin: HirOrigin<ast::Impl>,
}

impl<'db> Impl<'db> {
    pub fn span(self) -> LazyImplSpan<'db> {
        LazyImplSpan::new(self)
    }

    /// The associated constants: those written in the implementation, then
    /// those that the provider of a derive header generated.
    pub(in crate::core) fn consts(self, db: &'db dyn HirDb) -> &'db Vec<AssocConstDef<'db>> {
        match lower::header_members(db, GraphOwner::InherentHeader(self)) {
            Some(members) => &members.consts,
            None => self.authored_consts(db),
        }
    }

    /// The root of the graph that holds the generated members of this derive
    /// header.
    pub(in crate::core) fn members_root_id(self, db: &'db dyn HirDb) -> TrackedItemId<'db> {
        TrackedItemId::new(
            db,
            Some(self.id(db)),
            TrackedItemVariant::HeaderMembers,
            GraphOwner::InherentHeader(self),
        )
    }

    /// Returns the raw associated const definitions from the HIR.
    pub fn hir_consts(self, db: &'db dyn HirDb) -> &'db [AssocConstDef<'db>] {
        self.consts(db)
    }

    pub fn children_non_nested(
        self,
        db: &'db dyn HirDb,
    ) -> impl Iterator<Item = ItemKind<'db>> + 'db {
        ScopeId::from_item(self.into()).child_items(db)
    }

    pub fn funcs(self, db: &'db dyn HirDb) -> impl Iterator<Item = Func<'db>> + 'db {
        ScopeId::from_item(self.into())
            .child_items(db)
            .filter_map(|item| match item {
                ItemKind::Func(func) => Some(func),
                _ => None,
            })
    }

    pub fn scope(self) -> ScopeId<'db> {
        ScopeId::from_item(self.into())
    }

    /// Whether every member of this implementation is generated code of
    /// `ingot`: the implementation is itself generated there, or it is an
    /// inherent header `impl Type with (Provider)` written there, whose
    /// provider wrote all of its members. The header names no trait, so it is
    /// a written fact for nothing, and the authored tier of `ingot` hides its
    /// members as it hides those of a generated implementation.
    pub fn members_generated_in(self, db: &'db dyn HirDb, ingot: Ingot<'db>) -> bool {
        self.scope().is_within_generated(db, ingot)
            || (self.derive_provider(db).is_some() && self.top_mod(db).ingot(db) == ingot)
    }

    // raw type_ref access kept; shim exposes public ___tmp method.

    // Semantic `ty` lives in `crate::semantic`.
}

#[salsa::tracked]
#[derive(Debug, PartialOrd, Ord)]
pub struct Trait<'db> {
    #[returns(copy)]
    id: TrackedItemId<'db>,

    #[returns(copy)]
    pub name: Partial<IdentId<'db>>,

    #[returns(copy)]
    pub(in crate::core) attributes: AttrListId<'db>,
    #[returns(copy)]
    pub(in crate::core) modifiers: TraitModifiers,
    #[returns(copy)]
    pub(in crate::core) generic_params: GenericParamListId<'db>,
    pub(in crate::core) super_traits_refs: Vec<TraitRefId<'db>>,
    #[returns(copy)]
    pub(in crate::core) where_clause: WhereClauseId<'db>,
    pub(in crate::core) types: Vec<AssocTyDecl<'db>>,
    pub(in crate::core) consts: Vec<AssocConstDecl<'db>>,
    /// The effect rows: `uses E` in a trait, `uses E = ..` in an
    /// implementation.
    pub rows: Vec<AssocRow<'db>>,

    #[returns(copy)]
    pub top_mod: TopLevelMod<'db>,

    pub(crate) origin: HirOrigin<ast::Trait>,
}

/// A trait's visibility, and whether it is an `unsafe trait`, one whose
/// implementations assert a contract the compiler relies on without checking
/// it, so each is written `unsafe impl`.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash, salsa::SalsaValue)]
pub struct TraitModifiers {
    pub vis: Visibility,
    pub is_unsafe: bool,
}

impl<'db> Trait<'db> {
    pub fn span(self) -> LazyTraitSpan<'db> {
        LazyTraitSpan::new(self)
    }

    pub fn vis(self, db: &dyn HirDb) -> Visibility {
        self.modifiers(db).vis
    }

    pub fn is_unsafe(self, db: &dyn HirDb) -> bool {
        self.modifiers(db).is_unsafe
    }

    pub fn children_non_nested(
        self,
        db: &'db dyn HirDb,
    ) -> impl Iterator<Item = ItemKind<'db>> + 'db {
        let scope = ScopeId::from_item(self.into());
        let s_graph = scope.scope_graph(db);
        s_graph.child_items(scope)
    }

    pub fn scope(self) -> ScopeId<'db> {
        ScopeId::from_item(self.into())
    }

    pub fn methods(self, db: &'db dyn HirDb) -> impl Iterator<Item = Func<'db>> + 'db {
        let scope = ScopeId::from_item(self.into());
        let s_graph = scope.scope_graph(db);
        s_graph.child_items(scope).filter_map(|item| match item {
            ItemKind::Func(func) => Some(func),
            _ => None,
        })
    }

    pub fn assoc_ty(self, db: &'db dyn HirDb, name: IdentId<'db>) -> Option<&'db AssocTyDecl<'db>> {
        self.types(db)
            .iter()
            .find(|trait_type| trait_type.name.to_opt() == Some(name))
    }

    /// Returns the associated type declaration by index as used in scope graph.
    pub fn assoc_ty_by_index(self, db: &'db dyn HirDb, idx: usize) -> &'db AssocTyDecl<'db> {
        &self.types(db)[idx]
    }

    /// Whether an implementation of this trait gives outputs a proof alone
    /// does not: associated types or effect rows.
    pub fn has_assoc_outputs(self, db: &'db dyn HirDb) -> bool {
        !self.types(db).is_empty() || !self.rows(db).is_empty()
    }
}

#[derive(Debug, Clone, PartialEq, Eq, Hash, salsa::SalsaValue)]
pub struct AssocTyDecl<'db> {
    pub attributes: AttrListId<'db>,
    pub name: Partial<IdentId<'db>>,
    pub bounds: Vec<TypeBound<'db>>,
    pub default: Option<TypeId<'db>>,
}

impl AssocTyDecl<'_> {
    /// Whether the item is an associated shape, `shape Step`: an associated
    /// type of the `shape` kind.
    pub fn is_shape(&self) -> bool {
        self.bounds
            .iter()
            .any(|bound| matches!(bound, TypeBound::Kind(Partial::Present(KindBound::Shape))))
    }
}

/// An associated effect row: `uses E` in a trait, with an optional default
/// `uses E = (..)`, or `uses E = (..)` in an implementation.
#[derive(Debug, Clone, PartialEq, Eq, Hash, salsa::SalsaValue)]
pub struct AssocRow<'db> {
    pub name: Partial<IdentId<'db>>,
    /// The row's effects, if given.
    pub effects: Option<EffectParamListId<'db>>,
}

#[derive(Debug, Clone, PartialEq, Eq, Hash, salsa::SalsaValue)]
pub struct AssocConstDecl<'db> {
    pub attributes: AttrListId<'db>,
    pub name: Partial<IdentId<'db>>,
    pub ty: Partial<TypeId<'db>>,
    pub default: Option<Partial<Body<'db>>>,
}

#[salsa::tracked]
#[derive(Debug, PartialOrd, Ord)]
pub struct ImplTrait<'db> {
    #[returns(copy)]
    id: TrackedItemId<'db>,

    #[returns(copy)]
    pub(in crate::core) trait_ref: Partial<TraitRefId<'db>>,
    #[returns(copy)]
    pub(crate) type_ref: Partial<TypeId<'db>>,
    #[returns(copy)]
    pub(in crate::core) attributes: AttrListId<'db>,
    #[returns(copy)]
    pub(in crate::core) generic_params: GenericParamListId<'db>,
    #[returns(copy)]
    pub(in crate::core) where_clause: WhereClauseId<'db>,
    /// The types written in the implementation, and the outputs of a callable
    /// trait's sugar that no written type names; see [`ImplTrait::types`].
    pub(crate) authored_types: Vec<AssocTyDef<'db>>,
    /// The constants written in the implementation, not those of its provider;
    /// see [`ImplTrait::consts`].
    pub(in crate::core) authored_consts: Vec<AssocConstDef<'db>>,
    /// The effect rows: `uses E` in a trait, `uses E = ..` in an
    /// implementation.
    pub rows: Vec<AssocRow<'db>>,
    #[returns(copy)]
    pub(in crate::core) modifiers: ImplTraitModifiers<'db>,
    #[returns(copy)]
    pub top_mod: TopLevelMod<'db>,

    pub(crate) origin: HirOrigin<ast::ImplTrait>,
}

/// What an implementation's header adds to its trait and type.
#[derive(Debug, Clone, Copy, Default, PartialEq, Eq, Hash, salsa::SalsaValue)]
pub struct ImplTraitModifiers<'db> {
    /// `unsafe impl`, of an `unsafe trait`.
    pub is_unsafe: bool,
    /// `impl T for S as N`: a named implementation, out of ordinary lookup.
    pub selection_name: Option<IdentId<'db>>,
    /// `pub impl T for S as N`: the name's visibility, private by default.
    pub vis: Visibility,
    /// `impl T for S with (P)`: the provider of an explicit derive request,
    /// as written, with its arguments.
    pub derive_provider: Option<PathId<'db>>,
    /// A derive request uses the written callable signature to select its
    /// provider, including any output that impl lowering moves into members.
    pub derive_trait_ref: Option<TraitRefId<'db>>,
    /// The source range and slot of an attribute or message derive request.
    pub short_form_derive_site: Option<(parser::TextRange, u8)>,
    /// For an `unsafe impl` written in a quotation, the quotations that wrote
    /// and placed it, innermost first.
    pub quote_chain: Option<QuoteChain<'db>>,
    /// The index in `authored_types` where the outputs of the callable sugar
    /// start: the types before it were written in the implementation.
    pub out_type_start: Option<u16>,
}

impl<'db> ImplTrait<'db> {
    /// The associated types: those written in the implementation, those that
    /// the provider of a derive header generated, then the outputs of a
    /// callable trait's sugar that neither names.
    pub(crate) fn types(self, db: &'db dyn HirDb) -> &'db Vec<AssocTyDef<'db>> {
        match lower::header_members(db, GraphOwner::TraitHeader(self)) {
            Some(members) => &members.types,
            None => self.authored_types(db),
        }
    }

    /// The associated constants: those written in the implementation, then
    /// those that the provider of a derive header generated.
    pub(in crate::core) fn consts(self, db: &'db dyn HirDb) -> &'db Vec<AssocConstDef<'db>> {
        match lower::header_members(db, GraphOwner::TraitHeader(self)) {
            Some(members) => &members.consts,
            None => self.authored_consts(db),
        }
    }

    /// The root of the graph that holds the generated members of this derive
    /// header.
    pub(in crate::core) fn members_root_id(self, db: &'db dyn HirDb) -> TrackedItemId<'db> {
        TrackedItemId::new(
            db,
            Some(self.id(db)),
            TrackedItemVariant::HeaderMembers,
            GraphOwner::TraitHeader(self),
        )
    }

    /// `unsafe impl`, of an `unsafe trait`.
    pub fn is_unsafe(self, db: &'db dyn HirDb) -> bool {
        self.modifiers(db).is_unsafe
    }

    /// The name of a named implementation, `N` in `impl T for S as N`.
    pub fn selection_name(self, db: &'db dyn HirDb) -> Option<IdentId<'db>> {
        self.modifiers(db).selection_name
    }

    /// The visibility of a named implementation's name.
    pub fn vis(self, db: &'db dyn HirDb) -> Visibility {
        self.modifiers(db).vis
    }

    /// The provider path of an explicit derive request, `P` in
    /// `impl T for S with (P)`.
    pub fn derive_provider(self, db: &'db dyn HirDb) -> Option<PathId<'db>> {
        self.modifiers(db).derive_provider
    }

    pub fn short_form_derive_site(self, db: &'db dyn HirDb) -> Option<(parser::TextRange, u8)> {
        self.modifiers(db).short_form_derive_site
    }

    /// The modules of the quotations that wrote and placed this implementation,
    /// writer first and the outermost placer last. Empty for hand-written code,
    /// and for any implementation that is not an `unsafe impl`: only those keep
    /// their chain.
    pub fn quote_chain(self, db: &'db dyn HirDb) -> Vec<TopLevelMod<'db>> {
        self.modifiers(db)
            .quote_chain
            .map_or_else(Vec::new, |chain| chain.modules(db).clone())
    }

    pub fn span(self) -> LazyImplTraitSpan<'db> {
        LazyImplTraitSpan::new(self)
    }

    /// Returns the trait reference for this impl.
    pub fn hir_trait_ref(self, db: &'db dyn HirDb) -> Partial<TraitRefId<'db>> {
        self.trait_ref(db)
    }

    /// Returns the raw associated const definitions from the HIR.
    pub fn hir_consts(self, db: &'db dyn HirDb) -> &'db [AssocConstDef<'db>] {
        self.consts(db)
    }

    pub fn associated_type_span(
        self,
        db: &'db dyn HirDb,
        name: IdentId<'db>,
    ) -> Option<LazyTraitTypeSpan<'db>> {
        self.types(db)
            .iter()
            .position(|t| t.name.to_opt() == Some(name))
            .map(|idx| self.span().associated_type(idx))
    }

    pub fn children_non_nested(
        self,
        db: &'db dyn HirDb,
    ) -> impl Iterator<Item = ItemKind<'db>> + 'db {
        ScopeId::from_item(self.into()).child_items(db)
    }

    pub fn scope(self) -> ScopeId<'db> {
        ScopeId::from_item(self.into())
    }

    pub fn methods(self, db: &'db dyn HirDb) -> impl Iterator<Item = Func<'db>> + 'db {
        self.children_non_nested(db).filter_map(|item| match item {
            ItemKind::Func(func) => Some(func),
            _ => None,
        })
    }

    // raw type_ref access kept; shim exposes public ___tmp method.

    // Semantic `ty` lives in `crate::semantic`.
}

/// Where a member spliced into an implementation from a quotation was written:
/// the quote's module and the member's node in it. Authored members have none
/// and are located in their implementation's own syntax.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash, salsa::SalsaValue)]
pub struct GeneratedMemberSyntax<'db> {
    pub top_mod: TopLevelMod<'db>,
    pub node: parser::ast::SyntaxNodePtr,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash, salsa::SalsaValue)]
pub struct AssocTyDef<'db> {
    pub attributes: AttrListId<'db>,
    pub name: Partial<IdentId<'db>>,
    pub(crate) type_ref: Partial<TypeId<'db>>,
    /// Whether the item is written `shape Step = ..`, giving an associated
    /// shape, rather than `type`.
    pub is_shape: bool,
    pub generated: Option<GeneratedMemberSyntax<'db>>,
}

#[derive(Debug, Clone, PartialEq, Eq, Hash, salsa::SalsaValue)]
pub struct AssocConstDef<'db> {
    pub attributes: AttrListId<'db>,
    pub name: Partial<IdentId<'db>>,
    pub ty: Partial<TypeId<'db>>,
    pub value: Partial<Body<'db>>,
    /// Only meaningful for consts in inherent `impl` blocks; consts in trait
    /// impls inherit their visibility from the trait.
    pub vis: Visibility,
    pub generated: Option<GeneratedMemberSyntax<'db>>,
}

#[salsa::tracked]
#[derive(Debug, PartialOrd, Ord)]
pub struct Const<'db> {
    #[returns(copy)]
    id: TrackedItemId<'db>,

    #[returns(copy)]
    pub name: Partial<IdentId<'db>>,
    #[returns(copy)]
    pub(in crate::core) attributes: AttrListId<'db>,
    #[returns(copy)]
    pub(in crate::core) type_ref: Partial<TypeId<'db>>,
    #[returns(copy)]
    pub body: Partial<Body<'db>>,
    #[returns(copy)]
    pub vis: Visibility,
    #[returns(copy)]
    pub top_mod: TopLevelMod<'db>,

    pub(crate) origin: HirOrigin<ast::Const>,
}

impl<'db> Const<'db> {
    pub fn span(self) -> LazyConstSpan<'db> {
        LazyConstSpan::new(self)
    }

    pub fn scope(self) -> ScopeId<'db> {
        ScopeId::from_item(self.into())
    }

    // Semantic `ty` lives in `crate::semantic`.

    // raw type_ref access kept; shim exposes public ___tmp method.
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash, salsa::SalsaValue)]
pub struct StaticAssertComparison<'db> {
    pub op: CompBinOp,
    pub lhs: Body<'db>,
    pub rhs: Body<'db>,
}

#[salsa::tracked]
#[derive(Debug, PartialOrd, Ord)]
pub struct StaticAssert<'db> {
    #[returns(copy)]
    id: TrackedItemId<'db>,

    #[returns(copy)]
    pub(in crate::core) attributes: AttrListId<'db>,
    #[returns(copy)]
    pub condition: Body<'db>,
    #[returns(copy)]
    pub comparison: Option<StaticAssertComparison<'db>>,
    #[returns(copy)]
    pub top_mod: TopLevelMod<'db>,

    pub(crate) origin: HirOrigin<ast::StaticAssert>,
}

impl<'db> StaticAssert<'db> {
    pub fn span(self) -> LazyStaticAssertSpan<'db> {
        LazyStaticAssertSpan::new(self)
    }

    pub fn scope(self) -> ScopeId<'db> {
        ScopeId::from_item(self.into())
    }
}

#[salsa::tracked]
#[derive(Debug, PartialOrd, Ord)]
pub struct Use<'db> {
    #[returns(copy)]
    id: TrackedItemId<'db>,

    #[returns(copy)]
    pub(in crate::core) attributes: AttrListId<'db>,
    #[returns(copy)]
    pub path: Partial<super::UsePathId<'db>>,
    #[returns(copy)]
    pub alias: Option<Partial<UseAlias<'db>>>,
    #[returns(copy)]
    pub vis: Visibility,
    #[returns(copy)]
    pub top_mod: TopLevelMod<'db>,

    pub(crate) origin: HirOrigin<ast::Use>,
}

impl<'db> Use<'db> {
    pub fn span(self) -> LazyUseSpan<'db> {
        LazyUseSpan::new(self)
    }

    pub fn scope(self) -> ScopeId<'db> {
        ScopeId::from_item(self.into())
    }

    pub fn is_synthetic_use(self, db: &'db dyn HirDb) -> bool {
        matches!(self.origin(db), &HirOrigin::Synthetic)
    }

    /// Returns imported name if it is present and not a glob.
    pub fn imported_name(&self, db: &'db dyn HirDb) -> Option<IdentId<'db>> {
        if let Some(alias) = self.alias(db) {
            return match alias {
                Partial::Present(UseAlias::Ident(name)) => Some(name),
                _ => None,
            };
        }

        self.path(db).to_opt()?.last_ident(db)
    }

    /// Returns the span of imported name span if the use is not a glob.
    /// The returned span is
    /// 1. If the use has an alias, the span of the alias.
    /// 2. If the use has no alias, the span of the last segment of the path.
    pub fn imported_name_span(&self, db: &'db dyn HirDb) -> Option<DynLazySpan<'db>> {
        if self.is_glob(db) {
            return None;
        }

        if self.alias(db).is_some() {
            Some(self.span().alias().into())
        } else {
            let segment_len = self.path(db).to_opt()?.segment_len(db);
            Some(self.span().path().segment(segment_len - 1).into())
        }
    }

    pub fn glob_span(&self, db: &dyn HirDb) -> Option<DynLazySpan<'db>> {
        if !self.is_glob(db) {
            return None;
        }

        let segment_len = self.path(db).to_opt()?.segment_len(db);
        Some(self.span().path().segment(segment_len - 1).into())
    }

    pub fn is_glob(&self, db: &dyn HirDb) -> bool {
        self.path(db).to_opt().is_some_and(|path| path.is_glob(db))
    }

    pub fn is_unnamed(&self, db: &dyn HirDb) -> bool {
        if let Some(alias) = self.alias(db) {
            !matches!(alias, Partial::Present(UseAlias::Ident(_)))
        } else {
            false
        }
    }

    pub(crate) fn pretty_path(&self, db: &dyn HirDb) -> String {
        self.path(db)
            .to_opt()
            .map_or_else(|| "{invalid}".to_string(), |path| path.pretty_path(db))
    }
}

impl FuncModifiers {
    pub fn new(vis: Visibility, is_unsafe: bool, is_const: bool, is_extern: bool) -> Self {
        Self {
            vis,
            is_unsafe,
            is_const,
            is_extern,
            is_variadic: false,
        }
    }
}

#[salsa::interned]
#[derive(Debug)]
pub struct FieldDefListId<'db> {
    pub data: Vec<FieldDef<'db>>,
}

impl<'db> FieldDefListId<'db> {
    pub fn get_field(self, db: &'db dyn HirDb, name: IdentId<'db>) -> Option<&'db FieldDef<'db>> {
        self.data(db)
            .iter()
            .find(|field| field.name.to_opt() == Some(name))
    }

    pub fn field_idx(self, db: &dyn HirDb, name: IdentId<'db>) -> Option<usize> {
        self.data(db)
            .iter()
            .position(|field| field.name.to_opt() == Some(name))
    }

    fn format_initializer_args(self, db: &dyn HirDb) -> String {
        let args = self
            .data(db)
            .iter()
            .map(|field| {
                field
                    .name
                    .to_opt()
                    .map_or_else(|| "_".to_string(), |name| name.data(db).to_string())
            })
            .collect::<Vec<_>>()
            .join(", ");

        format!(" {{ {args} }}")
    }
}

#[derive(Debug, Copy, Clone, PartialEq, PartialOrd, Ord, Eq, Hash, salsa::SalsaValue)]
pub enum FieldParent<'db> {
    Struct(Struct<'db>),
    Contract(Contract<'db>),
    Variant(EnumVariant<'db>),
}

impl<'db> FieldParent<'db> {
    pub fn name(self, db: &'db dyn HirDb) -> Option<Cow<'db, str>> {
        match self {
            FieldParent::Struct(struct_) => Some(struct_.name(db).to_opt()?.data(db).into()),
            FieldParent::Contract(contract) => Some(contract.name(db).to_opt()?.data(db).into()),
            FieldParent::Variant(variant) => {
                let e = variant.enum_.name(db).to_opt()?.data(db);
                Some(format!("{e}::{}", variant.name(db)?).into())
            }
        }
    }

    pub fn kind_name(self) -> &'static str {
        match self {
            FieldParent::Struct(_) => "struct",
            FieldParent::Contract(_) => "contract",
            FieldParent::Variant(..) => "enum variant",
        }
    }

    pub fn scope(self) -> ScopeId<'db> {
        match self {
            FieldParent::Struct(struct_) => struct_.scope(),
            FieldParent::Contract(contract) => contract.scope(),
            FieldParent::Variant(variant) => variant.scope(),
        }
    }

    pub(in crate::core) fn fields_list(self, db: &'db dyn HirDb) -> FieldDefListId<'db> {
        match self {
            FieldParent::Struct(struct_) => struct_.fields(db),
            FieldParent::Contract(contract) => contract.hir_fields(db),
            FieldParent::Variant(variant) => match variant.kind(db) {
                VariantKind::Record(fields) => fields,
                _ => unreachable!(),
            },
        }
    }

    pub fn top_mod(self, db: &'db dyn HirDb) -> TopLevelMod<'db> {
        match self {
            FieldParent::Struct(i) => i.top_mod(db),
            FieldParent::Contract(i) => i.top_mod(db),
            FieldParent::Variant(i) => i.enum_.top_mod(db),
        }
    }

    pub fn field_name_span(self, idx: usize) -> DynLazySpan<'db> {
        match self {
            FieldParent::Struct(s) => s.span().fields().field(idx).name().into(),
            FieldParent::Contract(c) => c.span().fields().field(idx).name().into(),
            FieldParent::Variant(v) => v.span().fields().field(idx).name().into(),
        }
    }
}

#[derive(Debug, Clone, PartialEq, Eq, Hash, salsa::SalsaValue)]
pub struct FieldDef<'db> {
    pub attributes: AttrListId<'db>,
    pub is_event_indexed: bool,
    pub name: Partial<IdentId<'db>>,
    pub(in crate::core) type_ref: Partial<TypeId<'db>>,
    pub vis: Visibility,
    pub is_mut: bool,
    /// An `unsafe` field holds a value its type's safe methods trust:
    /// initializing or writing it needs an `unsafe` context, and reading it
    /// is safe.
    pub is_unsafe: bool,
    /// A contract field's `#[slot(e)]`: the constant `e`, the slot it starts
    /// at instead of the next free one.
    pub slot: Option<Body<'db>>,
}

impl<'db> FieldDef<'db> {
    pub(crate) fn new(
        attributes: AttrListId<'db>,
        name: Partial<IdentId<'db>>,
        type_ref: Partial<TypeId<'db>>,
        vis: Visibility,
        is_event_indexed: bool,
        is_mut: bool,
    ) -> Self {
        Self {
            attributes,
            is_event_indexed,
            name,
            type_ref,
            vis,
            is_mut,
            is_unsafe: false,
            slot: None,
        }
    }

    pub fn type_ref(&self) -> Partial<TypeId<'db>> {
        self.type_ref
    }

    pub fn is_mut(&self) -> bool {
        self.is_mut
    }
}

#[salsa::interned]
#[derive(Debug)]
pub struct VariantDefListId<'db> {
    pub data: Vec<VariantDef<'db>>,
}

#[derive(Debug, Clone, PartialEq, Eq, Hash, salsa::SalsaValue)]
pub struct VariantDef<'db> {
    pub attributes: AttrListId<'db>,
    pub name: Partial<IdentId<'db>>,
    pub kind: VariantKind<'db>,
}

impl VariantDef<'_> {
    /// Returns the human readable string of the expected variant initializer.
    /// ## Example
    /// When enum `E` is an variant defined as below:
    /// ```fe
    /// enum E {
    ///     V(u64, i32),
    ///     S { x: u64, y: i32 },
    /// }
    /// ```
    ///
    /// Then the method returns `(_, _)` for the first variant and ` { x, y }`
    /// for the second variant.
    pub fn format_initializer_args(&self, db: &dyn HirDb) -> String {
        match self.kind {
            VariantKind::Unit => "".to_string(),
            VariantKind::Tuple(tup) => {
                let args = (0..tup.len(db)).map(|_| "_").collect::<Vec<_>>().join(", ");
                format!("({args})")
            }

            VariantKind::Record(fields) => fields.format_initializer_args(db),
        }
    }
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash, salsa::SalsaValue)]
pub enum VariantKind<'db> {
    Unit,
    Tuple(TupleTypeId<'db>),
    Record(FieldDefListId<'db>),
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash, Default)]
pub enum Visibility {
    /// Unrestricted public visibility.
    Public,
    /// Private to the defining scope.
    #[default]
    Private,
    /// `pub(ingot)` — visible within the same ingot (like Rust's `pub(crate)`).
    PubIngot,
    /// `pub(super)` — visible within the parent module.
    PubSuper,
}

impl Visibility {
    /// Returns true only for unrestricted `pub`.
    pub fn is_pub(self) -> bool {
        self == Self::Public
    }
}

#[salsa::interned]
#[derive(Debug)]
pub struct TrackedItemId<'db> {
    #[returns(copy)]
    parent: Option<TrackedItemId<'db>>,
    variant: TrackedItemVariant<'db>,
    /// The scope graph that holds the item's scope. An item joined to a parent
    /// is held by the parent's graph.
    #[returns(copy)]
    pub(crate) owner: GraphOwner<'db>,
}

impl<'db> TrackedItemId<'db> {
    pub(crate) fn join(self, db: &'db dyn HirDb, variant: TrackedItemVariant<'db>) -> Self {
        Self::new(db, Some(self), variant, self.owner(db))
    }
}

#[derive(Debug, Clone, PartialEq, Eq, Hash, salsa::SalsaValue)]
pub enum TrackedItemVariant<'db> {
    TopLevelMod(IdentId<'db>),
    Mod(Partial<IdentId<'db>>),
    Func(Partial<IdentId<'db>>),
    Struct(Partial<IdentId<'db>>),
    Contract(Partial<IdentId<'db>>),
    Enum(Partial<IdentId<'db>>),
    TypeAlias(Partial<IdentId<'db>>),
    Impl(u32),
    Trait(Partial<IdentId<'db>>),
    ImplTrait(u32),
    Const(Partial<IdentId<'db>>),
    StaticAssert(u32),
    ContractInit,
    ContractRecvArm {
        recv_idx: u32,
        arm_idx: u32,
    },
    Use(Partial<super::UsePathId<'db>>),
    FuncBody,
    NamelessBody,
    StaticAssertCondition,
    WhereConstPredicate(u32),
    StaticAssertComparisonLhs,
    StaticAssertComparisonRhs,
    /// The root of the graph that holds the members of a derive header.
    HeaderMembers,
}

#[cfg(test)]
mod tests {
    use crate::test_db::HirAnalysisTestDb;
    use salsa::{Setter, plumbing::AsId};

    #[test]
    fn nested_item_identity_survives_reordering_and_distinguishes_parents() {
        let mut db = HirAnalysisTestDb::default();
        let file = db.new_stand_alone("nested_identity.fe".into(), "");
        let mut original = None;
        for source in [
            "mod left { fn same(_ x: u256) {}\nmod inner { fn same(_ x: bool) {} } }\nmod right { fn same(_ x: bool) {} }",
            "mod right { fn same(_ x: u256) {} }\nmod left { mod inner { fn same(_ x: u256) {} }\nfn same(_ x: bool) {} }",
            "mod left { fn same(_ x: u256) {}\nmod inner { fn same(_ x: bool) {} } }\nmod right { fn same(_ x: bool) {} }",
        ] {
            file.set_text(&mut db).to(source.into());
            let (module, _) = db.top_mod(file);
            db.assert_no_diags(module);
            let mut functions = module
                .all_funcs(&db)
                .iter()
                .copied()
                .map(|func| {
                    (
                        format!("{:?}", func.scope().pretty_path(&db)),
                        func.id(&db).as_id(),
                    )
                })
                .collect::<Vec<_>>();
            functions.sort_by(|(left, _), (right, _)| left.cmp(right));
            assert_eq!(functions.len(), 3);
            for (idx, (_, func)) in functions.iter().enumerate() {
                assert!(
                    functions
                        .iter()
                        .skip(idx + 1)
                        .all(|(_, other)| func != other)
                );
            }
            if let Some(original) = &original {
                assert_eq!(&functions, original);
            } else {
                original = Some(functions);
            }
        }
    }
}
