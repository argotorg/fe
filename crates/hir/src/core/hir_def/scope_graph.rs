use std::io;

use crate::core::lower::LowerDiagnostic;
use common::{
    indexmap::{IndexMap, IndexSet},
    ingot::Ingot,
};
use rustc_hash::FxHashSet;
use salsa::SalsaValue;

use super::{
    AssocConstDecl, AssocTyDecl, AttrListId, Body, Const, Contract, Enum, EnumVariant, ExprId,
    FieldDef, FieldParent, Func, FuncParam, GenericParam, IdentId, Impl, ImplTrait, ItemKind, Mod,
    Struct, TopLevelMod, Trait, TypeAlias, Use, VariantDef, VariantKind, Visibility,
    scope_graph_viz::ScopeGraphFormatter,
};
use crate::{
    HirDb,
    hir_def::{BodyKind, GenericParamOwner},
    span::DynLazySpan,
};

/// Represents a scope relation graph in a top-level module, or in a function
/// body that is lowered on its own (see [`Body::scope_graph`]).
#[derive(Debug, Clone, PartialEq, Eq, SalsaValue)]
pub struct ScopeGraph<'db> {
    /// The top-level module containing the scope graph.
    pub top_mod: TopLevelMod<'db>,
    /// The outermost scope of the graph: the top-level module, or the body.
    pub root: ScopeId<'db>,
    /// The scopes in the graph.
    pub scopes: IndexMap<ScopeId<'db>, Scope<'db>>,
    /// The all unresolved uses in the graph, this is used in name resolution.
    /// They are in the order the items were lowered, which is source order, so
    /// that the order of ambiguous candidates does not depend on how ids were
    /// allocated.
    pub unresolved_uses: Vec<Use<'db>>,
    /// The diagnostics reported while lowering the graph's items.
    pub lower_diagnostics: Vec<LowerDiagnostic>,
    /// Producer top-level modules referenced by cross-file quotations in this graph.
    pub quote_mods: Vec<TopLevelMod<'db>>,
    /// Producer top-level modules for items/bodies lowered from cross-file quotes.
    pub quoted_top_mods: IndexMap<ItemKind<'db>, TopLevelMod<'db>>,
    /// Generated items whose lexical parent is a producer scope in another
    /// module. Lowering records them; the module's linked graph adds each as
    /// the item's lexical edge, so lowering never reads the other module.
    pub foreign_origins: Vec<(ScopeId<'db>, super::AuthoredScope<'db>)>,
    /// Scoped demands and the implementation items lowered for them.
    pub(crate) scoped_implementations:
        Vec<(super::authored::ScopedDeriveDemandId<'db>, ImplTrait<'db>)>,
    /// Every derive header written in this graph, with where its generated
    /// members belong among what lowering reported and among the header's
    /// edges.
    pub(crate) header_slots: Vec<HeaderSlot<'db>>,
}

/// The scope graph that holds an item's scope: the graph of its module, or the
/// graph of the members that the provider of a derive header generated.
#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Hash, SalsaValue)]
pub enum GraphOwner<'db> {
    Module(TopLevelMod<'db>),
    /// A written trait header, `impl Tr for T with (P)`, or a short-form slot.
    TraitHeader(ImplTrait<'db>),
    /// A written inherent header, `impl T with (P)`.
    InherentHeader(Impl<'db>),
}

impl<'db> GraphOwner<'db> {
    /// The graph this owner names.
    pub fn graph(self, db: &'db dyn HirDb) -> &'db ScopeGraph<'db> {
        match self {
            GraphOwner::Module(top_mod) => top_mod.scope_graph(db),
            GraphOwner::TraitHeader(_) | GraphOwner::InherentHeader(_) => {
                &crate::lower::header_members(db, self)
                    .expect("an item owned by a header lives in the graph of its members")
                    .graph
            }
        }
    }
}

/// A derive header written in its module, and where its generated members
/// were spliced when the module was lowered: how many diagnostics, scopes and
/// edges of the header's scope preceded them, and the key its plan is filed
/// under (the range of the header, and the slot of a short form).
#[derive(Debug, Clone, Copy, PartialEq, Eq, SalsaValue)]
pub struct HeaderSlot<'db> {
    pub diagnostics: usize,
    pub scopes: usize,
    pub edges: usize,
    pub key: (parser::TextRange, Option<u8>),
    pub owner: GraphOwner<'db>,
}

impl<'db> ScopeEdge<'db> {
    /// The scope this edge reaches as a child, if it is a child edge.
    pub fn child(&self) -> Option<ScopeId<'db>> {
        match self.kind {
            EdgeKind::Lex(_)
            | EdgeKind::Super(_)
            | EdgeKind::Ingot(_)
            | EdgeKind::SelfTy(_)
            | EdgeKind::Self_(_) => None,

            _ => Some(self.dest),
        }
    }
}

impl<'db> ScopeGraph<'db> {
    /// Represents all item scopes in the graph in depth-first order.
    pub fn items_dfs<'a>(&'a self) -> impl Iterator<Item = ItemKind<'a>> + 'a {
        ScopeGraphItemIterDfs {
            graph: self,
            visited: Default::default(),
            stack: vec![self.root],
        }
    }

    /// Returns the direct child items of the given `scope`.
    pub fn child_items(&self, scope: ScopeId<'db>) -> impl Iterator<Item = ItemKind<'db>> + '_ {
        self.children(scope).filter_map(|child| child.to_item())
    }

    /// Returns the direct child scopes of the given `scope`
    pub fn children(&self, scope: ScopeId<'db>) -> impl Iterator<Item = ScopeId<'db>> + '_ {
        self.edges(scope).iter().filter_map(ScopeEdge::child)
    }

    /// Returns the all edges outgoing from the given `scope`.
    pub fn edges(&self, scope: ScopeId<'db>) -> &IndexSet<ScopeEdge<'db>> {
        let scope_data = self
            .scopes
            .get(&scope)
            .unwrap_or_else(|| panic!("no scope entry for key: {scope:?}"));
        &scope_data.edges
    }

    /// Write a scope graph as a dot file format to given `w`.
    pub fn write_as_dot(&self, db: &dyn HirDb, w: &mut impl io::Write) -> io::Result<()> {
        ScopeGraphFormatter::new(db, self).render(w)
    }

    pub fn scope_data(&self, scope: &ScopeId<'db>) -> &Scope<'_> {
        &self.scopes[scope]
    }
}

/// An reference to a `[ScopeData]` in a `ScopeGraph`.
#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Hash, SalsaValue)]
pub enum ScopeId<'db> {
    /// An item scope.
    Item(ItemKind<'db>),

    /// A generic parameter scope.
    GenericParam(ItemKind<'db>, u16),

    /// Trait associated type scope.
    TraitType(Trait<'db>, u16),
    /// Trait associated const scope.
    TraitConst(Trait<'db>, u16),
    /// Inherent impl associated const scope.
    ImplConst(Impl<'db>, u16),

    /// A function parameter scope.
    FuncParam(ItemKind<'db>, u16),

    /// A field scope.
    Field(FieldParent<'db>, u16),

    /// A variant scope.
    Variant(EnumVariant<'db>),

    /// A block scope.
    Block(Body<'db>, ExprId),
}
impl<'db> ScopeId<'db> {
    /// Returns the top level module containing this scope.
    pub fn top_mod(&self, db: &'db dyn HirDb) -> TopLevelMod<'db> {
        match self {
            ScopeId::Item(item) => item.top_mod(db),
            ScopeId::GenericParam(item, _) => item.top_mod(db),
            ScopeId::TraitType(t, _) => t.top_mod(db),
            ScopeId::TraitConst(t, _) => t.top_mod(db),
            ScopeId::ImplConst(i, _) => i.top_mod(db),
            ScopeId::FuncParam(item, _) => item.top_mod(db),
            ScopeId::Field(p, _) => p.top_mod(db),
            ScopeId::Variant(v) => v.enum_.top_mod(db),
            ScopeId::Block(body, _) => body.top_mod(db),
        }
    }

    /// Whether preparation published this scope's item into a declaration it
    /// was not written in: it is generated code, even where it joined an
    /// authored declaration, such as a derive header. This is the one test of
    /// "published"; the questions below build on it.
    pub fn is_published(self, db: &'db dyn HirDb) -> bool {
        self.data(db).publication_parent.is_some()
    }

    /// Whether this scope is, or lies inside, a published item: generated code
    /// of whichever package asked for it. A body that a quotation lowered, and
    /// each block in it, is generated code too, whatever item it belongs to: a
    /// generated constant's value is not published as an item of its own, but
    /// what it holds is as much generated as the body of a generated function.
    pub fn is_in_published_item(self, db: &'db dyn HirDb) -> bool {
        let mut scope = Some(self);
        while let Some(current) = scope {
            if current.is_published(db) {
                return true;
            }
            if let ScopeId::Item(ItemKind::Body(body)) | ScopeId::Block(body, _) = current
                && !body.quote_origins(db).frames.is_empty()
            {
                return true;
            }
            scope = current.parent(db);
        }
        false
    }

    /// Whether this scope is an item that generation added to a module of
    /// `ingot`: a function, constant or implementation that a provider's output
    /// put among the module's items. This is the question a name lookup asks,
    /// because only such an item is bound by its name in a module. Generated
    /// items of a dependency are ordinary items of that dependency, so they are
    /// generated in the dependency's ingot only.
    pub fn is_generated_in(self, db: &'db dyn HirDb, ingot: Ingot<'db>) -> bool {
        matches!(
            self.data(db).publication_parent,
            Some(ScopeId::Item(ItemKind::Mod(_) | ItemKind::TopMod(_)))
        ) && self.ingot(db) == ingot
    }

    /// Whether this scope is generated code of `ingot`: an item that generation
    /// added to a module of it, a member that a provider gave to an authored
    /// derive header, or anything written inside either, such as an
    /// implementation in the body of a generated function. This is the
    /// question the tables of implementations, methods and constants ask,
    /// because they list an implementation wherever it is written. For a name
    /// lookup only the item itself is hidden ([`Self::is_generated_in`]): a
    /// local item inside generated code is lexically inner and shadows, as it
    /// does anywhere.
    pub fn is_within_generated(self, db: &'db dyn HirDb, ingot: Ingot<'db>) -> bool {
        self.ingot(db) == ingot && self.is_in_published_item(db)
    }

    /// The module whose syntax this scope was lowered from. A generated item
    /// is published into its target module but written in its producer's
    /// quotation, which is its lexical parent; everything else is in `top_mod`.
    pub fn syntax_top_mod(self, db: &'db dyn HirDb) -> TopLevelMod<'db> {
        let mut scope = self;
        loop {
            match scope {
                ScopeId::Item(ItemKind::Body(body)) | ScopeId::Block(body, _) => {
                    return body.syntax_top_mod(db);
                }
                ScopeId::Item(ItemKind::TopMod(top_mod)) => return top_mod,
                _ => {}
            }
            if scope.is_published(db) {
                return scope
                    .lex_parent(db)
                    .map_or_else(|| scope.top_mod(db), |producer| producer.top_mod(db));
            }
            match scope.parent(db) {
                Some(parent) => scope = parent,
                None => return scope.top_mod(db),
            }
        }
    }

    /// Convert an item to a scope id.
    pub fn from_item(item: ItemKind<'db>) -> Self {
        Self::Item(item)
    }

    /// Convert a scope id to an item if the scope is an item.
    pub fn to_item(self) -> Option<ItemKind<'db>> {
        match self {
            ScopeId::Item(item) => Some(item),
            _ => None,
        }
    }

    /// Returns the body if this is a block scope or body item scope.
    ///
    /// Block scopes are created for code blocks within function bodies.
    /// Returns `None` for other scope types.
    pub fn body(self) -> Option<Body<'db>> {
        match self {
            ScopeId::Block(body, _) => Some(body),
            ScopeId::Item(ItemKind::Body(body)) => Some(body),
            _ => None,
        }
    }

    /// Returns the nearest item that contains this scope.
    /// If the scope is item itself, returns the item.
    pub fn item(self) -> ItemKind<'db> {
        match self {
            ScopeId::Item(item) => item,
            ScopeId::GenericParam(item, _) => item,
            ScopeId::FuncParam(item, _) => item,
            ScopeId::TraitType(t, _) => t.into(),
            ScopeId::TraitConst(t, _) => t.into(),
            ScopeId::ImplConst(i, _) => i.into(),
            ScopeId::Field(FieldParent::Struct(s), _) => s.into(),
            ScopeId::Field(FieldParent::Contract(c), _) => c.into(),
            ScopeId::Field(FieldParent::Variant(v), _) | ScopeId::Variant(v) => v.enum_.into(),
            ScopeId::Block(body, _) => body.into(),
        }
    }

    /// Resolves the `ScopeId` to `T`.
    /// Returns `None` if the resolution is not defined for this scope.
    pub fn resolve_to<T>(self, db: &'db dyn HirDb) -> Option<T>
    where
        T: FromScope<'db>,
    {
        T::from_scope(self, db)
    }

    /// Returns attributes being applied to the scope.
    pub fn attrs(self, db: &'db dyn HirDb) -> Option<AttrListId<'db>> {
        match self {
            ScopeId::Item(item) => item.attrs(db),
            ScopeId::Field(..) => {
                let def: &FieldDef = self.resolve_to(db)?;
                Some(def.attributes)
            }
            ScopeId::Variant(..) => {
                let def: &VariantDef = self.resolve_to(db)?;
                Some(def.attributes)
            }
            ScopeId::TraitType(t, idx) => t.types(db).get(idx as usize).map(|d| d.attributes),
            ScopeId::TraitConst(t, idx) => t.consts(db).get(idx as usize).map(|d| d.attributes),
            ScopeId::ImplConst(i, idx) => i.consts(db).get(idx as usize).map(|d| d.attributes),
            _ => None,
        }
    }

    /// Returns the scope graph containing this scope.
    pub fn scope_graph(self, db: &'db dyn HirDb) -> &'db ScopeGraph<'db> {
        match self {
            ScopeId::Item(ItemKind::Body(body)) | ScopeId::Block(body, _) => body.scope_graph(db),
            // The constants that a header's provider generated follow the written
            // ones, in the graph of the generated members.
            ScopeId::ImplConst(impl_, idx) if idx as usize >= impl_.authored_consts(db).len() => {
                GraphOwner::InherentHeader(impl_).graph(db)
            }
            _ => self.item().graph_owner(db).graph(db),
        }
    }

    /// The edges of this scope. A derive header's edges include those to the
    /// members its provider generated, which its own graph does not hold.
    pub fn edges(self, db: &'db dyn HirDb) -> &'db IndexSet<ScopeEdge<'db>> {
        if let ScopeId::Item(item) = self
            && let Some(members) = crate::lower::header_members_of_item(db, item)
        {
            return &members.header_edges;
        }
        self.scope_graph(db).edges(self)
    }

    /// Returns `true` if `scope` is reachable from `self` by following only
    /// lexical edges.
    pub fn is_lex_child(self, db: &dyn HirDb, scope: &ScopeId) -> bool {
        if self.top_mod(db) != scope.top_mod(db) {
            return false;
        }

        match self.lex_parent(db) {
            Some(lex_parent) => {
                if &lex_parent == scope {
                    return true;
                }
                lex_parent.is_lex_child(db, scope)
            }
            None => false,
        }
    }

    /// Returns `true` if `self` is a transitive reflexive child of `of`.
    pub fn is_transitive_child_of(self, db: &dyn HirDb, of: ScopeId) -> bool {
        let mut pending = vec![self];
        let mut seen = FxHashSet::default();
        while let Some(scope) = pending.pop() {
            if !seen.insert(scope) {
                continue;
            }
            if scope == of {
                return true;
            }
            pending.extend(scope.lex_parent(db));
            pending.extend(scope.parent(db));
        }

        false
    }

    /// Return the `IngotDescription` containing the scope.
    pub fn ingot(self, db: &'db dyn HirDb) -> Ingot<'db> {
        self.top_mod(db).ingot(db)
    }

    /// Returns the `Scope` data for this scope.
    pub fn data(self, db: &'db dyn HirDb) -> &'db Scope<'db> {
        self.scope_graph(db).scope_data(&self)
    }

    /// Returns the parent scope of this scope.
    /// The parent scope is
    /// 1. the lexical parent if it exists
    /// 2. the parent module if 1. does not exist
    pub fn parent(self, db: &'db dyn HirDb) -> Option<Self> {
        if let Some(publication) = self.data(db).publication_parent {
            return Some(publication);
        }
        let mut super_dest = None;
        // The edges of the graph itself hold every lexical and `super` edge, in
        // the order of [`Self::edges`]; asking for a header's generated members
        // here would make the query that lowers them wait for itself.
        for edge in &self.data(db).edges {
            if let EdgeKind::Lex(_) = edge.kind {
                return Some(edge.dest);
            }
            if let EdgeKind::Super(_) = edge.kind {
                super_dest = Some(edge.dest);
            }
        }
        super_dest
    }

    /// Returns the lexical parent scope of this scope.
    pub fn lex_parent(self, db: &'db dyn HirDb) -> Option<Self> {
        self.data(db)
            .edges
            .iter()
            .find(|e| matches!(e.kind, EdgeKind::Lex(_)))
            .map(|e| e.dest)
    }

    /// Returns the parent module of this scope.
    pub fn parent_module(self, db: &'db dyn HirDb) -> Option<Self> {
        let parent_item = self.parent_item(db)?;
        match parent_item {
            ItemKind::Mod(_) | ItemKind::TopMod(_) => Some(Self::Item(parent_item)),
            _ => {
                let parent_id = Self::from_item(parent_item);
                parent_id.parent_module(db)
            }
        }
    }

    /// Returns the direct child items of the given `scope`.
    pub fn child_items(self, db: &'db dyn HirDb) -> impl Iterator<Item = ItemKind<'db>> + 'db {
        self.children(db).filter_map(|child| child.to_item())
    }

    /// Returns the direct child scopes of the given `scope`
    pub fn children(self, db: &'db dyn HirDb) -> impl Iterator<Item = ScopeId<'db>> + 'db {
        self.edges(db).iter().filter_map(ScopeEdge::child)
    }

    /// Returns all items visible in this scope for the specified domain(s).
    ///
    /// This includes items from imports, direct child items, and parent scopes.
    /// Requires `HirAnalysisDb` for name resolution.
    ///
    /// # Example
    /// ```ignore
    /// use hir::analysis::name_resolution::NameDomain;
    ///
    /// // Get all values and types visible in this scope
    /// let items = scope.items_in_scope(db, NameDomain::VALUE | NameDomain::TYPE);
    /// ```
    pub fn items_in_scope(
        self,
        db: &'db dyn crate::analysis::HirAnalysisDb,
        domain: crate::analysis::name_resolution::NameDomain,
    ) -> &'db common::indexmap::IndexMap<String, crate::analysis::name_resolution::NameRes<'db>>
    {
        crate::analysis::name_resolution::items_in_scope(db, self, domain)
    }

    /// Returns `true` if the scope is a type.
    pub fn is_type(self) -> bool {
        match self {
            ScopeId::Item(item) => item.is_type(),
            ScopeId::GenericParam(..) => true,
            _ => false,
        }
    }

    /// Returns the item that contains this scope.
    pub fn parent_item(self, db: &'db dyn HirDb) -> Option<ItemKind<'db>> {
        let mut parent = self.parent(db)?;
        loop {
            match parent {
                ScopeId::Item(item) => return Some(item),
                _ => {
                    parent = parent.parent(db)?;
                }
            }
        }
    }

    pub fn name(self, db: &'db dyn HirDb) -> Option<IdentId<'db>> {
        match self {
            ScopeId::Item(item) => item.name(db),

            ScopeId::Variant(..) => self.resolve_to::<&VariantDef>(db)?.name.to_opt(),

            ScopeId::Field(..) => self.resolve_to::<&FieldDef>(db)?.name.to_opt(),

            ScopeId::FuncParam(..) => {
                let param: &FuncParam = self.resolve_to(db)?;
                param.binding_name()
            }

            ScopeId::GenericParam(..) => {
                let param: &GenericParam = self.resolve_to(db)?;
                param.name().to_opt()
            }

            ScopeId::TraitType(t, idx) => t.assoc_ty_by_index(db, idx as usize).name.to_opt(),
            ScopeId::TraitConst(t, idx) => t.const_by_index(idx as usize).name(db),
            ScopeId::ImplConst(i, idx) => i.consts(db).get(idx as usize)?.name.to_opt(),

            ScopeId::Block(..) => None,
        }
    }

    pub fn name_span(self, db: &'db dyn HirDb) -> Option<DynLazySpan<'db>> {
        match self {
            // A trait implementation is named, if at all, by its selection
            // name.
            ScopeId::Item(ItemKind::ImplTrait(impl_trait)) => impl_trait
                .selection_name(db)
                .map(|_| impl_trait.span().selection_name().into()),

            ScopeId::Item(item) => item.name_span(),

            ScopeId::Variant(v) => Some(v.span().name().into()),

            ScopeId::Field(p, idx) => Some(p.field_name_span(idx as usize)),

            ScopeId::FuncParam(parent, idx) => {
                let func: Func = parent.try_into().unwrap();
                let param_span = func.span().params().param(idx as usize);
                Some(param_span.name().into())
            }

            ScopeId::GenericParam(parent, idx) => {
                let parent_owner = GenericParamOwner::from_item_opt(parent)?;
                let param_span = parent_owner.params_span().param(idx as usize);
                let param = parent_owner.param_view(db, idx as usize);
                match param.param {
                    GenericParam::Type(_) => Some(param_span.into_type_param().name().into()),
                    GenericParam::Const(_) => Some(param_span.into_const_param().name().into()),
                }
            }

            ScopeId::TraitType(t, idx) => {
                Some(t.span().item_list().assoc_type(idx as usize).name().into())
            }
            ScopeId::TraitConst(t, idx) => {
                Some(t.span().item_list().assoc_const(idx as usize).name().into())
            }
            ScopeId::ImplConst(i, idx) => {
                Some(i.span().associated_const(idx as usize).name().into())
            }

            ScopeId::Block(..) => None,
        }
    }

    pub fn kind_name(&self) -> &'static str {
        match self {
            ScopeId::Item(item) => item.kind_name(),
            ScopeId::GenericParam(_, _) => "type",
            ScopeId::TraitType(..) => "associated type",
            ScopeId::TraitConst(..) => "associated const",
            ScopeId::ImplConst(..) => "associated const",
            ScopeId::FuncParam(_, _) => "value",
            ScopeId::Field(_, _) => "field",
            ScopeId::Variant(..) => "value",
            ScopeId::Block(_, _) => "block",
        }
    }

    pub fn pretty_path(self, db: &dyn HirDb) -> Option<String> {
        // NOTE: `ScopeId::ImplConst` resolves to `None` here. Its qualified path
        // is `<target type>::<const name>`, but the target type may be imported
        // from another module (`mod b { use a::Foo; impl Foo { const X } }`),
        // which needs name resolution and thus `HirAnalysisDb`. Tooling must use
        // `crate::core::semantic::scope_qualified_path` for inherent consts.
        let name = match self {
            ScopeId::Block(body, expr) => format!("{{block{}}}", body.iter_block(db)[&expr]),
            ScopeId::Item(ItemKind::Body(body)) => match body.body_kind(db) {
                BodyKind::FuncBody => "{fn_body}".to_string(),
                BodyKind::Anonymous => "{anonymous_body}".to_string(),
            },
            _ => self.name(db)?.data(db).clone(),
        };

        if let Some(parent) = self.parent(db) {
            let parent_path = parent.pretty_path(db)?;
            Some(format!("{parent_path}::{name}"))
        } else {
            Some(name)
        }
    }
}

/// All item scopes of a module in depth-first order, whichever graph holds
/// them: the module's own, or the graph of the members that a derive header's
/// provider generated. The order is that of [`ScopeGraph::items_dfs`] over a
/// graph that held every member itself. Lazily lowered function bodies are
/// left out.
pub fn module_items_dfs<'db>(
    db: &'db dyn HirDb,
    top_mod: TopLevelMod<'db>,
) -> impl Iterator<Item = ItemKind<'db>> + 'db {
    module_items(db, top_mod).iter().copied()
}

#[salsa::tracked(returns(ref))]
fn module_items<'db>(db: &'db dyn HirDb, top_mod: TopLevelMod<'db>) -> Vec<ItemKind<'db>> {
    // A module with no generated members is held by its own graph alone, and
    // the walk of that graph is the walk below.
    if crate::lower::module_header_members(db, top_mod).is_empty() {
        return top_mod.scope_graph(db).items_dfs().collect();
    }
    let root = ScopeId::Item(ItemKind::TopMod(top_mod));
    let graphs: FxHashSet<ScopeId<'db>> = crate::lower::module_graphs(db, top_mod)
        .into_iter()
        .map(|graph| graph.root)
        .collect();
    let mut visited = FxHashSet::<ScopeId<'db>>::default();
    let mut stack = vec![root];
    let mut items = Vec::new();
    while let Some(scope) = stack.pop() {
        visited.insert(scope);
        for edge in scope.edges(db).iter().rev() {
            let dest = edge.dest;
            if visited.contains(&dest)
                || !matches!(dest, ScopeId::Item(_) | ScopeId::Block(..))
                || !is_in_module_graphs(db, top_mod, &graphs, dest)
            {
                continue;
            }
            stack.push(dest);
        }
        if let Some(item) = scope.to_item() {
            items.push(item);
        }
    }
    items
}

/// Whether `scope` is held by one of the graphs of `top_mod`, given by their
/// roots (see `lower::module_graphs`).
fn is_in_module_graphs<'db>(
    db: &'db dyn HirDb,
    top_mod: TopLevelMod<'db>,
    graphs: &FxHashSet<ScopeId<'db>>,
    scope: ScopeId<'db>,
) -> bool {
    if scope.top_mod(db) != top_mod {
        return false;
    }
    let graph = scope.scope_graph(db);
    graphs.contains(&graph.root) && graph.scopes.contains_key(&scope)
}

struct ScopeGraphItemIterDfs<'db, 'a> {
    graph: &'a ScopeGraph<'db>,
    visited: FxHashSet<ScopeId<'db>>,
    stack: Vec<ScopeId<'db>>,
}

impl<'db> std::iter::Iterator for ScopeGraphItemIterDfs<'db, '_> {
    type Item = ItemKind<'db>;

    fn next(&mut self) -> Option<ItemKind<'db>> {
        while let Some(scope) = self.stack.pop() {
            self.visited.insert(scope);
            for edge in self.graph.edges(scope).iter().rev() {
                let dest = edge.dest;
                if !self.graph.scopes.contains_key(&dest) || self.visited.contains(&dest) {
                    continue;
                }

                match dest {
                    ScopeId::Item(_) | ScopeId::Block(..) => {
                        self.stack.push(dest);
                    }

                    _ => {}
                }
            }

            if let Some(item) = scope.to_item() {
                return Some(item);
            }
        }

        None
    }
}

#[derive(Debug, Clone, PartialEq, Eq, SalsaValue)]
pub struct Scope<'db> {
    pub id: ScopeId<'db>,
    pub edges: IndexSet<ScopeEdge<'db>>,
    pub vis: Visibility,
    /// Generated item membership, distinct from its lexical producer scope.
    pub publication_parent: Option<ScopeId<'db>>,
}

impl<'db> Scope<'db> {
    pub fn new(kind: ScopeId<'db>, vis: Visibility) -> Self {
        Self {
            id: kind,
            edges: Default::default(),
            vis,
            publication_parent: None,
        }
    }
}

/// An edge of the scope graph.
/// The edge contains the destination of the edge and the kind of the edge.
/// [`EdgeKind`] is contains supplementary information about the destination
/// scope, which is used for name resolution.
#[derive(Debug, Clone, PartialEq, Eq, PartialOrd, Ord, Hash, SalsaValue)]
pub struct ScopeEdge<'db> {
    pub dest: ScopeId<'db>,
    pub kind: EdgeKind<'db>,
}

/// A specific edge property definitions.
///
/// NOTE: The internal types of each variants contains very small amount of
/// information, the reason why we need to prepare each internal types is to
/// allow us to implement traits to each edges directly.
#[derive(
    Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Hash, derive_more::From, SalsaValue,
)]
pub enum EdgeKind<'db> {
    /// An edge to a lexical parent scope.
    Lex(LexEdge),
    /// An edge to a module.
    Mod(ModEdge<'db>),
    /// An edge to a type.
    Type(TypeEdge<'db>),
    /// An edge to a trait.
    Trait(TraitEdge<'db>),
    /// An edge from a trait to an associated type.
    TraitType(TraitTypeEdge<'db>),
    /// An edge from a scope to a generic parameter.
    GenericParam(GenericParamEdge<'db>),
    /// An edge to a value. The value is either a function or a
    /// constant.
    Value(ValueEdge<'db>),
    /// An edge to a named implementation, by its name.
    Impl(ImplEdge<'db>),
    /// An edge to a field definition scope.
    Field(FieldEdge<'db>),
    /// An edge to a enum variant definition scope.
    Variant(VariantEdge<'db>),
    /// An edge to a module that is referenced by a `super` keyword.
    Super(SuperEdge),
    /// An edge to an ingot that is referenced by a `ingot` keyword.
    Ingot(IngotEdge),
    /// An edge to a scope that is referenced by a `self` keyword.
    Self_(SelfEdge),
    /// An edge to a scope that is referenced by a `Self` keyword.
    SelfTy(SelfTyEdge),
    /// An edge to an anonymous scope, e.g., `impl` or function body.
    Anon(AnonEdge),
}

impl<'db> EdgeKind<'db> {
    pub fn lex() -> Self {
        EdgeKind::Lex(LexEdge())
    }

    pub fn mod_(ident: IdentId<'db>) -> Self {
        EdgeKind::Mod(ident.into())
    }

    pub fn type_(ident: IdentId<'db>) -> Self {
        EdgeKind::Type(ident.into())
    }

    pub fn trait_(ident: IdentId<'db>) -> Self {
        EdgeKind::Trait(ident.into())
    }

    pub fn generic_param(ident: IdentId<'db>) -> Self {
        EdgeKind::GenericParam(ident.into())
    }

    pub fn value(ident: IdentId<'db>) -> Self {
        EdgeKind::Value(ident.into())
    }

    pub fn impl_(ident: IdentId<'db>) -> Self {
        EdgeKind::Impl(ident.into())
    }

    pub fn field(ident: IdentId<'db>) -> Self {
        EdgeKind::Field(ident.into())
    }

    pub fn variant(ident: IdentId<'db>) -> Self {
        EdgeKind::Variant(ident.into())
    }

    pub fn super_() -> Self {
        EdgeKind::Super(SuperEdge())
    }

    pub fn ingot() -> Self {
        EdgeKind::Ingot(IngotEdge())
    }

    pub fn self_ty() -> Self {
        EdgeKind::SelfTy(SelfTyEdge())
    }

    pub fn self_() -> Self {
        EdgeKind::Self_(SelfEdge())
    }

    pub fn anon() -> Self {
        EdgeKind::Anon(AnonEdge())
    }

    pub fn trait_type(ident: IdentId<'db>) -> Self {
        EdgeKind::TraitType(ident.into())
    }
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Hash)]
pub struct LexEdge();

#[derive(
    Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Hash, derive_more::From, SalsaValue,
)]
pub struct ModEdge<'db>(pub IdentId<'db>);

#[derive(
    Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Hash, derive_more::From, SalsaValue,
)]
pub struct TypeEdge<'db>(pub IdentId<'db>);

#[derive(
    Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Hash, derive_more::From, SalsaValue,
)]
pub struct TraitEdge<'db>(pub IdentId<'db>);

#[derive(
    Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Hash, derive_more::From, SalsaValue,
)]
pub struct TraitTypeEdge<'db>(pub IdentId<'db>);

#[derive(
    Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Hash, derive_more::From, SalsaValue,
)]
pub struct ValueEdge<'db>(pub IdentId<'db>);

#[derive(
    Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Hash, derive_more::From, SalsaValue,
)]
pub struct ImplEdge<'db>(pub IdentId<'db>);

#[derive(
    Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Hash, derive_more::From, SalsaValue,
)]
pub struct GenericParamEdge<'db>(pub IdentId<'db>);

#[derive(
    Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Hash, derive_more::From, SalsaValue,
)]
pub struct FieldEdge<'db>(pub IdentId<'db>);

#[derive(
    Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Hash, derive_more::From, SalsaValue,
)]
pub struct VariantEdge<'db>(pub IdentId<'db>);

#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Hash)]
pub struct SuperEdge();

#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Hash)]
pub struct IngotEdge();

#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Hash, derive_more::From)]
pub struct SelfTyEdge();

#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Hash, derive_more::From)]
pub struct SelfEdge();

#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Hash)]
pub struct AnonEdge();

pub trait FromScope<'db>: Sized {
    fn from_scope(scope: ScopeId<'db>, db: &'db dyn HirDb) -> Option<Self>;
}

impl<'db> FromScope<'db> for ItemKind<'db> {
    fn from_scope(scope: ScopeId<'db>, _db: &'db dyn HirDb) -> Option<Self> {
        match scope {
            ScopeId::Item(item) => Some(item),
            _ => None,
        }
    }
}

macro_rules! item_from_scope {
    ($($item_ty: ty,)*) => {
        $(
        impl<'db> FromScope<'db> for $item_ty {
            fn from_scope(scope: ScopeId<'db>, db: &'db dyn HirDb) -> Option<Self> {
                scope.resolve_to::<ItemKind>(db).and_then(|item| item.try_into().ok())
            }
        }
        )*
    };
}

item_from_scope! {
    TopLevelMod<'db>,
    Mod<'db>,
    Func<'db>,
    Struct<'db>,
    Contract<'db>,
    Enum<'db>,
    TypeAlias<'db>,
    Impl<'db>,
    Trait<'db>,
    ImplTrait<'db>,
    Const<'db>,
    Use<'db>,
    Body<'db>,
}

impl<'db> FromScope<'db> for &'db FieldDef<'db> {
    fn from_scope(scope: ScopeId<'db>, db: &'db dyn HirDb) -> Option<Self> {
        let ScopeId::Field(parent, idx) = scope else {
            return None;
        };
        let idx = idx as usize;

        match parent {
            FieldParent::Struct(s) => Some(&s.fields(db).data(db)[idx]),
            FieldParent::Contract(c) => Some(&c.hir_fields(db).data(db)[idx]),
            FieldParent::Variant(v) => match v.kind(db) {
                VariantKind::Record(fields) => Some(&fields.data(db)[idx]),
                _ => unreachable!(),
            },
        }
    }
}

impl<'db> FromScope<'db> for &'db VariantDef<'db> {
    fn from_scope(scope: ScopeId<'db>, db: &'db dyn HirDb) -> Option<Self> {
        let ScopeId::Variant(v) = scope else {
            return None;
        };
        Some(v.def(db))
    }
}

impl<'db> FromScope<'db> for &'db FuncParam<'db> {
    fn from_scope(scope: ScopeId<'db>, db: &'db dyn HirDb) -> Option<Self> {
        let ScopeId::FuncParam(parent, idx) = scope else {
            return None;
        };

        let func: Func = parent.try_into().unwrap();
        func.params_list(db)
            .to_opt()
            .map(|params| &params.data(db)[idx as usize])
    }
}

impl<'db> FromScope<'db> for &'db GenericParam<'db> {
    fn from_scope(scope: ScopeId<'db>, db: &'db dyn HirDb) -> Option<Self> {
        let ScopeId::GenericParam(parent, idx) = scope else {
            return None;
        };

        let parent = GenericParamOwner::from_item_opt(parent).unwrap();
        Some(parent.param_view(db, idx as usize).param)
    }
}

impl<'db> FromScope<'db> for &'db AssocTyDecl<'db> {
    fn from_scope(scope: ScopeId<'db>, db: &'db dyn HirDb) -> Option<Self> {
        let ScopeId::TraitType(t, idx) = scope else {
            return None;
        };
        Some(t.assoc_ty_by_index(db, idx as usize))
    }
}

impl<'db> FromScope<'db> for &'db AssocConstDecl<'db> {
    fn from_scope(scope: ScopeId<'db>, db: &'db dyn HirDb) -> Option<Self> {
        let ScopeId::TraitConst(t, idx) = scope else {
            return None;
        };
        Some(&t.consts(db)[idx as usize])
    }
}

#[cfg(test)]
mod tests {

    use crate::{
        hir_def::{
            ItemKind,
            scope_graph::{FieldParent, ScopeId},
        },
        test_db::TestDb,
    };

    #[test]
    fn item_free_func_bodies_are_lowered_on_demand() {
        let mut db = TestDb::default();
        let text = r#"
            fn lazy() { let x = { 1 } }
            fn eager() { struct S {} }
        "#;

        let file = db.standalone_file(text);
        let graph = db.parse_source(file);
        let &[lazy, eager] = graph.top_mod.all_funcs(&db).as_slice() else {
            panic!("expected two functions");
        };
        let lazy_body = lazy.body(&db).unwrap();
        let eager_body = eager.body(&db).unwrap();

        assert!(!graph.scopes.contains_key(&lazy_body.scope()));
        assert!(graph.scopes.contains_key(&eager_body.scope()));
        assert_eq!(lazy_body.scope().scope_graph(&db).root, lazy_body.scope());
        assert_eq!(lazy_body.containing_func(&db), Some(lazy));
        let items: Vec<_> = graph
            .top_mod
            .all_items(&db)
            .iter()
            .copied()
            .filter(|item| !matches!(item, ItemKind::TopMod(_) | ItemKind::Use(_)))
            .collect();
        assert_eq!(
            items[..4],
            [
                ItemKind::Func(lazy),
                ItemKind::Body(lazy_body),
                ItemKind::Func(eager),
                ItemKind::Body(eager_body),
            ]
        );
    }

    #[test]
    fn item_tree() {
        let mut db = TestDb::default();

        let text = r#"
            mod foo {
                fn bar() {}
                extern {
                    fn baz()
                }
            }

            enum MyEnum {}

            mod baz {
                struct MyS {}
            }
        "#;

        let file = db.standalone_file(text);
        let top_mod = db.parse_source(file).top_mod;
        let items: Vec<_> = top_mod
            .all_items(&db)
            .iter()
            .copied()
            .filter(|item| !matches!(item, ItemKind::Use(use_) if use_.is_synthetic_use(&db)))
            .collect();
        assert_eq!(items.len(), 8);

        for (i, item) in items.into_iter().enumerate() {
            match i {
                0 => assert!(matches!(item, ItemKind::TopMod(_))),
                1 => assert!(matches!(item, ItemKind::Mod(_))),
                2 => match item {
                    ItemKind::Func(func) => assert!(!func.is_extern(&db)),
                    other => panic!("expected func at index {i}, got {other:?}"),
                },
                3 => assert!(matches!(item, ItemKind::Body(_))),
                4 => match item {
                    ItemKind::Func(func) => assert!(func.is_extern(&db)),
                    other => panic!("expected func at index {i}, got {other:?}"),
                },
                5 => assert!(matches!(item, ItemKind::Enum(_))),
                6 => assert!(matches!(item, ItemKind::Mod(_))),
                7 => assert!(matches!(item, ItemKind::Struct(_))),
                _ => unreachable!(),
            }
        }
    }

    #[test]
    fn enum_record_fields() {
        let mut db = TestDb::default();

        let text = r#"
            enum Foo {
                X { a: i8, b: i8 },
            }
        "#;

        let file = db.standalone_file(text);
        let scope_graph = db.parse_source(file);
        let root = scope_graph.top_mod.scope();
        let enum_ = scope_graph
            .children(root)
            .find(
                |scope| !matches!(scope.item(), ItemKind::Use(use_) if use_.is_synthetic_use(&db)),
            )
            .unwrap();
        assert!(matches!(enum_.item(), ItemKind::Enum(_)));

        let variant = scope_graph.children(enum_).next().unwrap();
        assert!(matches!(variant, ScopeId::Variant(..)));

        let field = scope_graph.children(variant).next().unwrap();
        assert!(matches!(field, ScopeId::Field(FieldParent::Variant(..), _)));
    }

    #[test]
    fn msg_variant_fields() {
        let mut db = TestDb::default();

        // msg blocks are desugared into modules containing structs and impl MsgVariant
        let text = r#"
            msg Foo {
                Bar { a: u8, b: u8 } -> bool,
            }
        "#;

        let file = db.standalone_file(text);
        let scope_graph = db.parse_source(file);
        let root = scope_graph.top_mod.scope();

        // The msg block becomes a module with #[msg] attribute
        let msg_mod = scope_graph
            .children(root)
            .find(|scope| matches!(scope.item(), ItemKind::Mod(_)))
            .unwrap();
        assert!(matches!(msg_mod.item(), ItemKind::Mod(_)));

        // Skip the Use item (implicit import) and find the struct
        let variant_struct = scope_graph
            .children(msg_mod)
            .find(|scope| matches!(scope.item(), ItemKind::Struct(_)))
            .unwrap();
        assert!(matches!(variant_struct.item(), ItemKind::Struct(_)));

        // Check that there's also an ImplTrait for MsgVariant
        let impl_trait = scope_graph
            .children(msg_mod)
            .find(|scope| matches!(scope.item(), ItemKind::ImplTrait(_)))
            .unwrap();
        assert!(matches!(impl_trait.item(), ItemKind::ImplTrait(_)));

        // Fields are now struct fields, not msg variant fields
        let field = scope_graph.children(variant_struct).next().unwrap();
        assert!(matches!(field, ScopeId::Field(FieldParent::Struct(..), _)));
    }
}
