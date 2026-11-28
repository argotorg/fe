use super::LowerDiagnostic;
use cranelift_entity::{EntityRef, PrimaryMap, entity_impl};
use rustc_hash::{FxHashMap, FxHashSet};

use crate::{
    HirDb,
    hir_def::{
        AssocConstDef, AuthoredLocator, AuthoredScope, Body, Enum, EnumVariant, ExprId,
        FieldDefListId, FieldParent, Func, FuncParamListId, FuncParamName, GenericParamListId,
        GenericParamOwner, HirIngot, Impl, ImplTrait, ItemKind, TopLevelMod, TrackedItemId,
        TrackedItemVariant, Trait, Use, VariantDefListId, VariantKind, Visibility,
        authored::ScopedDeriveDemandId,
        scope_graph::{EdgeKind, GraphOwner, HeaderSlot, Scope, ScopeEdge, ScopeGraph, ScopeId},
    },
};

/// An [`ScopeGraph`] builder that is used to construct the scope in the hir
/// lowering phase.
//
// The difficulty in constructing a scope graph lies in that the ScopeId must
// hold the corresponding HIR node to represent the scope. However, because HIR
// nodes tracked by salsa are immutable, it is only possible to create HIR nodes
// once the lowering of the item is completely finished. This means that a
// ScopeId can only be constructed after the completion of lowering, or at the
// end point of the scope.
//
// Therefore, the builder's `enter_*_scope` method group does not take any
// concrete item information as arguments. When the `enter_*_scope` method group
// is called, the builder constructs a dummy scope and sets up the relationship
// between this dummy scope and other scopes. Then, when the `leave_*_scope`
// method group is called, the builder substitutes the dummy scope with the real
// scope while keeping the relationship between scopes intact.
pub(super) struct ScopeGraphBuilder<'db> {
    pub(super) db: &'db dyn HirDb,
    pub(super) top_mod: TopLevelMod<'db>,
    /// The function whose body is lowered on its own into the graph.
    pub(super) lazy_func: Option<Func<'db>>,
    graph: IntermediateScopeGraph<'db>,
    scope_stack: Vec<NodeId>,
    module_stack: Vec<NodeId>,
    id_stack: Vec<TrackedItemId<'db>>,
    quote_mod_stack: Vec<Option<TopLevelMod<'db>>>,
    declared_blocks: Vec<FxHashMap<NodeId, Option<ExprId>>>,
    quoted_origins: Vec<(ItemKind<'db>, AuthoredScope<'db>)>,
    header_slots: Vec<HeaderSlot<'db>>,
    /// Set when the graph holds the members of a derive header: the header's
    /// scope, which roots the graph and lives in the graph of its module, and
    /// how many scopes of the module were entered before the header's members.
    header: Option<(ScopeId<'db>, usize)>,
}

impl<'db> ScopeGraphBuilder<'db> {
    pub(super) fn enter_top_mod(db: &'db dyn HirDb, top_mod: TopLevelMod<'db>) -> Self {
        let mut builder = Self {
            db,
            top_mod,
            lazy_func: None,
            graph: IntermediateScopeGraph::default(),
            scope_stack: Default::default(),
            module_stack: Default::default(),
            id_stack: Default::default(),
            quote_mod_stack: Default::default(),
            declared_blocks: vec![],
            quoted_origins: vec![],
            header_slots: vec![],
            header: None,
        };

        let id = TrackedItemId::new(
            db,
            None,
            TrackedItemVariant::TopLevelMod(top_mod.name(db)),
            GraphOwner::Module(top_mod),
        );
        builder.enter_item_scope(id, true, None);
        builder
    }

    /// Starts a graph for the body of `func`, which the caller lowers next.
    pub(super) fn enter_func_body(db: &'db dyn HirDb, func: Func<'db>) -> Self {
        Self {
            db,
            top_mod: func.top_mod(db),
            lazy_func: Some(func),
            graph: IntermediateScopeGraph::default(),
            scope_stack: Default::default(),
            module_stack: Default::default(),
            id_stack: vec![func.id(db)],
            quote_mod_stack: Default::default(),
            declared_blocks: vec![],
            quoted_origins: vec![],
            header_slots: vec![],
            header: None,
        }
    }

    /// Starts a graph for the members that the provider of the derive header
    /// `header` generated. Its root is the header's scope, a proxy that holds
    /// only the edges to those members; the header itself is in the graph of
    /// its module.
    pub(super) fn enter_header_members(
        db: &'db dyn HirDb,
        top_mod: TopLevelMod<'db>,
        header: ItemKind<'db>,
        root_id: TrackedItemId<'db>,
        visible_scopes: usize,
    ) -> Self {
        let mut builder = Self {
            db,
            top_mod,
            lazy_func: None,
            graph: IntermediateScopeGraph::default(),
            scope_stack: Default::default(),
            module_stack: Default::default(),
            id_stack: vec![root_id],
            quote_mod_stack: Default::default(),
            declared_blocks: vec![],
            quoted_origins: vec![],
            header_slots: vec![],
            header: Some((ScopeId::Item(header), visible_scopes)),
        };
        let scope = ScopeId::Item(header);
        let root = builder.graph.push(scope, Scope::new(scope, header.vis(db)));
        builder.scope_stack.push(root);
        builder
    }

    /// How many edges the current scope has so far.
    pub(super) fn current_scope_edge_count(&self) -> usize {
        let node = *self.scope_stack.last().unwrap();
        self.graph.edges.get(&node).map_or(0, Vec::len)
    }

    /// How many scopes this graph has entered so far.
    pub(super) fn scope_count(&self) -> usize {
        self.graph.nodes.len()
    }

    pub(super) fn push_header_slot(&mut self, slot: HeaderSlot<'db>) {
        self.header_slots.push(slot);
    }

    pub(super) fn build(self, lower_diagnostics: Vec<LowerDiagnostic>) -> ScopeGraph<'db> {
        self.graph
            .build(self.top_mod, lower_diagnostics, self.header_slots)
    }

    pub(super) fn record_scoped_implementation(
        &mut self,
        demand: ScopedDeriveDemandId<'db>,
        item: ImplTrait<'db>,
    ) {
        self.graph.scoped_implementations.push((demand, item));
    }

    pub(super) fn enter_item_scope(
        &mut self,
        id: TrackedItemId<'db>,
        is_mod: bool,
        quote_top_mod: Option<TopLevelMod<'db>>,
    ) {
        self.id_stack.push(id);
        self.quote_mod_stack.push(quote_top_mod);
        self.enter_scope_impl(is_mod);
    }

    pub(super) fn enter_body_scope(
        &mut self,
        id: TrackedItemId<'db>,
        quote_top_mod: Option<TopLevelMod<'db>>,
    ) {
        self.declared_blocks.push(FxHashMap::default());
        self.enter_item_scope(id, false, quote_top_mod);
    }

    pub(super) fn intern_quote_mod(&mut self, quote_top_mod: TopLevelMod<'db>) -> u16 {
        if let Some(idx) = self
            .graph
            .quote_mods
            .iter()
            .position(|&mod_| mod_ == quote_top_mod)
        {
            idx as u16
        } else {
            let idx = self.graph.quote_mods.len() as u16;
            self.graph.quote_mods.push(quote_top_mod);
            idx
        }
    }

    pub(super) fn leave_item_scope(&mut self, item: ItemKind<'db>) {
        use ItemKind::*;

        self.id_stack.pop();
        if let Some(Some(quote_top_mod)) = self.quote_mod_stack.pop() {
            self.graph.quoted_top_mods.insert(item, quote_top_mod);
        }
        let item_node = self.scope_stack.pop().unwrap();
        self.initialize_item_scope(item_node, item);

        if let ItemKind::TopMod(top_mod) = item {
            debug_assert!(self.scope_stack.is_empty());
            self.graph.add_edge(item_node, item_node, EdgeKind::self_());

            self.graph.add_external_edge(
                item_node,
                ScopeId::Item(top_mod.ingot(self.db).root_mod(self.db).into()),
                EdgeKind::ingot(),
            );
            for child in top_mod.child_top_mods(self.db) {
                let child_name = child.name(self.db);
                let edge = EdgeKind::mod_(child_name);
                self.graph
                    .add_external_edge(item_node, ScopeId::Item(child.into()), edge)
            }

            if let Some(parent) = top_mod.parent(self.db) {
                let edge = EdgeKind::super_();
                self.graph
                    .add_external_edge(item_node, ScopeId::Item(parent.into()), edge);
            }
            self.module_stack.pop().unwrap();

            return;
        }

        // The root of a lazily lowered body's graph, whose lexical parent is
        // its function in the module graph.
        let Some(&parent_node) = self.scope_stack.last() else {
            let (Some(func), Body(body)) = (self.lazy_func, item) else {
                unreachable!()
            };
            self.graph
                .add_external_edge(item_node, func.scope(), EdgeKind::lex());
            self.finalize_block_scopes(body);
            return;
        };
        let parent_to_child_edge = match item {
            Mod(inner) => {
                self.module_stack.pop().unwrap();

                match self.module_stack.last() {
                    Some(&enclosing) => {
                        self.graph
                            .add_edge(item_node, enclosing, EdgeKind::super_());
                    }
                    // In the graph of a header's members, the enclosing module
                    // is the one that holds the header.
                    None => {
                        let enclosing = self
                            .header
                            .and_then(|(header, _)| header.parent_module(self.db))
                            .expect("a header is written in a module");
                        self.graph.add_positioned_external_edge(
                            item_node,
                            enclosing,
                            EdgeKind::super_(),
                        );
                    }
                }
                self.graph.add_external_edge(
                    item_node,
                    ScopeId::Item(self.top_mod.ingot(self.db).root_mod(self.db).into()),
                    EdgeKind::ingot(),
                );
                self.graph.add_edge(item_node, item_node, EdgeKind::self_());

                inner
                    .name(self.db)
                    .to_opt()
                    .map_or_else(EdgeKind::anon, EdgeKind::mod_)
            }

            Func(inner) => {
                self.graph.add_lex_edge(item_node, parent_node);
                self.add_generic_param_scope(
                    item_node,
                    inner.into(),
                    GenericParamOwner::from(inner).params_list(self.db),
                );
                if let Some(params) = inner.params_list(self.db).to_opt() {
                    self.add_func_param_scope(item_node, inner.into(), params);
                }

                // Add self_ty edge if this function is inside a trait or impl
                if !self.scope_stack.is_empty() {
                    let parent_scope_id = self.graph.nodes[parent_node].0;
                    if let Some(parent_item) = parent_scope_id.to_item() {
                        match parent_item {
                            ItemKind::Trait(_) => {
                                // Function is inside a trait, add edge to trait for Self resolution
                                self.graph
                                    .add_edge(item_node, parent_node, EdgeKind::self_ty());
                            }
                            ItemKind::Impl(_) | ItemKind::ImplTrait(_) => {
                                // Function is inside an impl, add edge to impl for Self resolution
                                self.graph
                                    .add_edge(item_node, parent_node, EdgeKind::self_ty());
                            }
                            _ => {}
                        }
                    }
                }

                inner
                    .name(self.db)
                    .to_opt()
                    .map_or_else(EdgeKind::anon, EdgeKind::value)
            }

            Struct(inner) => {
                self.graph.add_lex_edge(item_node, parent_node);
                self.add_field_scope(item_node, FieldParent::Struct(inner), inner.fields(self.db));
                self.add_generic_param_scope(
                    item_node,
                    inner.into(),
                    inner.generic_params(self.db),
                );
                self.graph
                    .add_edge(item_node, item_node, EdgeKind::self_ty());
                inner
                    .name(self.db)
                    .to_opt()
                    .map_or_else(EdgeKind::anon, EdgeKind::type_)
            }

            Contract(inner) => {
                self.graph.add_lex_edge(item_node, parent_node);
                self.add_field_scope(
                    item_node,
                    FieldParent::Contract(inner),
                    inner.hir_fields(self.db),
                );
                self.graph
                    .add_edge(item_node, item_node, EdgeKind::self_ty());

                inner
                    .name(self.db)
                    .to_opt()
                    .map_or_else(EdgeKind::anon, EdgeKind::type_)
            }

            Enum(inner) => {
                self.graph.add_lex_edge(item_node, parent_node);
                self.add_variant_scope(item_node, inner, inner.variants_list(self.db));
                self.add_generic_param_scope(
                    item_node,
                    inner.into(),
                    inner.generic_params(self.db),
                );
                self.graph
                    .add_edge(item_node, item_node, EdgeKind::self_ty());
                inner
                    .name(self.db)
                    .to_opt()
                    .map_or_else(EdgeKind::anon, EdgeKind::type_)
            }

            TypeAlias(inner) => {
                self.graph.add_lex_edge(item_node, parent_node);
                self.add_generic_param_scope(
                    item_node,
                    inner.into(),
                    inner.generic_params(self.db),
                );
                inner
                    .name(self.db)
                    .to_opt()
                    .map_or_else(EdgeKind::anon, EdgeKind::type_)
            }

            Impl(inner) => {
                self.graph.add_lex_edge(item_node, parent_node);
                self.add_generic_param_scope(
                    item_node,
                    inner.into(),
                    inner.generic_params(self.db),
                );
                self.add_impl_const_scope(item_node, inner);
                self.graph
                    .add_edge(item_node, item_node, EdgeKind::self_ty());
                EdgeKind::anon()
            }

            Trait(inner) => {
                self.graph.add_lex_edge(item_node, parent_node);
                self.add_generic_param_scope(
                    item_node,
                    inner.into(),
                    inner.generic_params(self.db),
                );
                self.add_trait_type_scope(item_node, inner);
                self.add_trait_const_scope(item_node, inner);
                self.graph
                    .add_edge(item_node, item_node, EdgeKind::self_ty());
                inner
                    .name(self.db)
                    .to_opt()
                    .map_or_else(EdgeKind::anon, EdgeKind::trait_)
            }

            ImplTrait(inner) => {
                self.graph.add_lex_edge(item_node, parent_node);
                self.add_generic_param_scope(
                    item_node,
                    inner.into(),
                    inner.generic_params(self.db),
                );
                self.graph
                    .add_edge(item_node, item_node, EdgeKind::self_ty());
                // A named implementation's name is an item name.
                inner
                    .selection_name(self.db)
                    .map_or_else(EdgeKind::anon, EdgeKind::impl_)
            }

            Const(inner) => {
                self.graph.add_lex_edge(item_node, parent_node);
                inner
                    .name(self.db)
                    .to_opt()
                    .map_or_else(EdgeKind::anon, EdgeKind::value)
            }

            StaticAssert(_) => {
                self.graph.add_lex_edge(item_node, parent_node);
                EdgeKind::anon()
            }

            Use(use_) => {
                self.graph.unresolved_uses.insert(use_);

                self.graph.add_lex_edge(item_node, parent_node);
                EdgeKind::anon()
            }

            Body(body) => {
                self.graph.add_lex_edge(item_node, parent_node);
                self.finalize_block_scopes(body);
                EdgeKind::anon()
            }

            _ => unreachable!(),
        };

        self.graph
            .add_edge(parent_node, item_node, parent_to_child_edge);
    }

    pub(super) fn find_item_by_range(&self, range: parser::TextRange) -> Option<ItemKind<'db>> {
        find_record_by_range(
            self.db,
            self.top_mod,
            self.graph.nodes.values().map(|(scope, _)| *scope),
            range,
        )
    }

    /// Whether this graph holds the members of a derive header.
    pub(super) fn is_header_graph(&self) -> bool {
        self.header.is_some()
    }

    /// In the graph of a header's members, how many scopes of the module were
    /// entered before them: the declarations lowering had seen.
    pub(super) fn visible_module_scopes(&self) -> Option<usize> {
        self.header.map(|(_, visible)| visible)
    }

    /// Keep target discovery edges while giving the whole generated item
    /// its producer lexical origin. Its body remains a child of the item.
    pub(super) fn defer_quoted_item_origin(
        &mut self,
        item: ItemKind<'db>,
        producer: AuthoredScope<'db>,
    ) {
        self.quoted_origins.push((item, producer));
    }

    pub(super) fn apply_quoted_function_origins(&mut self) {
        for (item, producer) in std::mem::take(&mut self.quoted_origins) {
            self.set_quoted_item_origin(item, producer);
        }
    }

    pub(super) fn set_quoted_item_origin(
        &mut self,
        item: ItemKind<'db>,
        producer: AuthoredScope<'db>,
    ) {
        let item_node = self
            .graph
            .nodes
            .iter()
            .find_map(|(node, (scope, _))| (*scope == ScopeId::Item(item)).then_some(node))
            .expect("generated item scope");
        let (publication_node, publication) = self
            .graph
            .edges
            .get(&item_node)
            .and_then(|edges| {
                edges
                    .iter()
                    .find(|(_, kind)| matches!(kind, EdgeKind::Lex(_)))
            })
            .map(|(node, _)| (*node, self.graph.nodes[*node].0))
            .expect("generated item retains its publication scope");
        self.graph
            .edges
            .entry(item_node)
            .or_default()
            .retain(|(_, kind)| !matches!(kind, EdgeKind::Lex(_)));
        self.graph.nodes[item_node].1.publication_parent = Some(publication);
        if matches!(
            publication,
            ScopeId::Item(ItemKind::ImplTrait(_) | ItemKind::Impl(_) | ItemKind::Trait(_))
        ) {
            self.graph
                .add_edge(item_node, publication_node, EdgeKind::self_ty());
        }
        // A producer in another module is linked after lowering: its scope
        // graph may itself contain code generated from this module.
        if producer.top_mod(self.db) != self.top_mod {
            self.graph.foreign_origins.push((item_node, producer));
            return;
        }
        // The scopes of the module are in the graph of the module, not in the
        // graph of a header's members: the edge follows the item's own edges.
        if self.header.is_some() {
            let dest = super::resolve_authored_scope(self.db, producer);
            self.graph
                .add_positioned_external_edge(item_node, dest, EdgeKind::lex());
            return;
        }
        let AuthoredLocator::Producer { module, block } = producer.locator(self.db) else {
            unreachable!("a quotation's origin is its producer scope")
        };
        let lexical_scope = find_producer_scope(
            self.db,
            self.top_mod,
            self.graph.nodes.values().map(|(scope, _)| *scope),
            module,
            block,
        );
        let lexical = self
            .graph
            .nodes
            .iter()
            .find_map(|(node, (scope, _))| (*scope == lexical_scope).then_some(node))
            .expect("validated producer scope exists in copied source");
        self.graph.add_lex_edge(item_node, lexical);
    }

    pub(super) fn joined_id(&self, variant: TrackedItemVariant<'db>) -> TrackedItemId<'db> {
        self.id_stack.last().unwrap().join(self.db, variant)
    }

    pub(super) fn enter_block_scope(&mut self) {
        let node = self.enter_scope_impl(false);
        self.declared_blocks.last_mut().unwrap().insert(node, None);
    }

    pub(super) fn leave_block_scope(&mut self, block: ExprId) {
        let block_node = self.scope_stack.pop().unwrap();
        let parent_node = *self.scope_stack.last().unwrap();
        *self
            .declared_blocks
            .last_mut()
            .unwrap()
            .get_mut(&block_node)
            .unwrap() = Some(block);
        self.graph.add_lex_edge(block_node, parent_node);
        self.graph
            .add_edge(parent_node, block_node, EdgeKind::anon());
    }

    fn enter_scope_impl(&mut self, is_mod: bool) -> NodeId {
        // Create dummy scope, the scope kind is initialized when leaving the scope.
        let (dummy_scope_id, dummy_scope) = self.dummy_scope();
        let id = self.graph.push(dummy_scope_id, dummy_scope);
        self.scope_stack.push(id);
        if is_mod {
            self.module_stack.push(id);
        }
        id
    }

    fn initialize_item_scope(&mut self, node: NodeId, item: ItemKind<'db>) {
        self.graph.initialize_item_scope(self.db, node, item)
    }

    fn finalize_block_scopes(&mut self, body: Body<'db>) {
        for (node, block) in self.declared_blocks.pop().unwrap() {
            self.graph.finalize_block_scope(node, body, block.unwrap());
        }
    }

    fn add_field_scope(
        &mut self,
        parent_node: NodeId,
        parent: FieldParent<'db>,
        fields: FieldDefListId<'db>,
    ) {
        for (i, field) in fields.data(self.db).iter().enumerate() {
            let scope_id = ScopeId::Field(parent, i as u16);
            let scope_data = Scope::new(scope_id, field.vis);

            let field_node = self.graph.push(scope_id, scope_data);
            self.graph.add_lex_edge(field_node, parent_node);
            let kind = field
                .name
                .to_opt()
                .map_or_else(EdgeKind::anon, EdgeKind::field);
            self.graph.add_edge(parent_node, field_node, kind)
        }
    }

    fn add_variant_scope(
        &mut self,
        parent_node: NodeId,
        parent_item: Enum<'db>,
        variants: VariantDefListId<'db>,
    ) {
        let parent_vis = parent_item.vis(self.db);

        for (i, variant_def) in variants.data(self.db).iter().enumerate() {
            let variant = EnumVariant::new(parent_item, i);
            let scope_id = ScopeId::Variant(variant);
            let scope_data = Scope::new(scope_id, parent_vis);

            let variant_node = self.graph.push(scope_id, scope_data);
            self.graph.add_lex_edge(variant_node, parent_node);
            let kind = variant_def
                .name
                .to_opt()
                .map_or_else(EdgeKind::anon, EdgeKind::variant);

            if let VariantKind::Record(fields) = variant_def.kind {
                self.add_field_scope(variant_node, FieldParent::Variant(variant), fields)
            }

            self.graph.add_edge(parent_node, variant_node, kind)
        }
    }

    fn add_func_param_scope(
        &mut self,
        parent_node: NodeId,
        parent_item: ItemKind<'db>,
        params: FuncParamListId<'db>,
    ) {
        for (i, param) in params.data(self.db).iter().enumerate() {
            let scope_id = ScopeId::FuncParam(parent_item, i as u16);
            let scope = Scope::new(scope_id, Visibility::Private);
            let func_param_node = self.graph.push(scope_id, scope);

            self.graph.add_lex_edge(func_param_node, parent_node);
            let kind = param
                .name
                .to_opt()
                .map_or_else(EdgeKind::anon, |name| match name {
                    FuncParamName::Ident(ident) | FuncParamName::Destructured(ident) => {
                        EdgeKind::value(ident)
                    }
                    FuncParamName::Underscore | FuncParamName::Spread => EdgeKind::anon(),
                });
            self.graph.add_edge(parent_node, func_param_node, kind)
        }
    }

    fn add_generic_param_scope(
        &mut self,
        parent_node: NodeId,
        parent_item: ItemKind<'db>,
        params: GenericParamListId<'db>,
    ) {
        for (i, param) in params.data(self.db).iter().enumerate() {
            let scope_id = ScopeId::GenericParam(parent_item, i as u16);
            let scope = Scope::new(scope_id, Visibility::Private);

            let generic_param_node = self.graph.push(scope_id, scope);
            self.graph.add_lex_edge(generic_param_node, parent_node);
            let kind = param
                .name()
                .to_opt()
                .map_or_else(EdgeKind::anon, EdgeKind::generic_param);
            self.graph.add_edge(parent_node, generic_param_node, kind)
        }
    }

    fn add_trait_type_scope(&mut self, parent_node: NodeId, trait_: Trait<'db>) {
        for (i, trait_type) in trait_.types(self.db).iter().enumerate() {
            let scope_id = ScopeId::TraitType(trait_, i as u16);
            let scope = Scope::new(scope_id, Visibility::Private);
            let trait_type_node = self.graph.push(scope_id, scope);

            self.graph.add_lex_edge(trait_type_node, parent_node);
            let kind = trait_type
                .name
                .to_opt()
                .map_or_else(EdgeKind::anon, EdgeKind::trait_type);
            self.graph.add_edge(parent_node, trait_type_node, kind)
        }
    }

    fn add_trait_const_scope(&mut self, parent_node: NodeId, trait_: Trait<'db>) {
        for (i, assoc_const) in trait_.consts(self.db).iter().enumerate() {
            let scope_id = ScopeId::TraitConst(trait_, i as u16);
            let scope = Scope::new(scope_id, Visibility::Private);
            let const_node = self.graph.push(scope_id, scope);

            self.graph.add_lex_edge(const_node, parent_node);
            let kind = assoc_const
                .name
                .to_opt()
                .map_or_else(EdgeKind::anon, EdgeKind::value);
            self.graph.add_edge(parent_node, const_node, kind)
        }
    }

    /// The scopes of the constants written in the implementation. Those that
    /// a provider generated are in the graph of its members.
    fn add_impl_const_scope(&mut self, parent_node: NodeId, impl_: Impl<'db>) {
        self.add_impl_const_nodes(parent_node, impl_, 0, impl_.authored_consts(self.db));
    }

    /// The scopes of the constants that the provider of the inherent header
    /// `impl_` generated, numbered after the written ones.
    pub(super) fn add_generated_impl_consts(
        &mut self,
        impl_: Impl<'db>,
        consts: &[AssocConstDef<'db>],
    ) {
        let root = *self
            .scope_stack
            .first()
            .expect("the root of a header graph");
        let first = impl_.authored_consts(self.db).len();
        self.add_impl_const_nodes(root, impl_, first, consts);
    }

    fn add_impl_const_nodes(
        &mut self,
        parent_node: NodeId,
        impl_: Impl<'db>,
        first: usize,
        consts: &[AssocConstDef<'db>],
    ) {
        for (i, assoc_const) in consts.iter().enumerate() {
            let scope_id = ScopeId::ImplConst(impl_, (first + i) as u16);
            let scope = Scope::new(scope_id, assoc_const.vis);
            let const_node = self.graph.push(scope_id, scope);

            self.graph.add_lex_edge(const_node, parent_node);
            let kind = assoc_const
                .name
                .to_opt()
                .map_or_else(EdgeKind::anon, EdgeKind::value);
            self.graph.add_edge(parent_node, const_node, kind)
        }
    }

    fn dummy_scope(&self) -> (ScopeId<'db>, Scope<'db>) {
        let scope_id = ScopeId::Item(self.top_mod.into());
        (scope_id, Scope::new(scope_id, Visibility::Public))
    }
}

/// The struct or enum declared at `range` of `top_mod`, among `scopes`.
pub(super) fn find_record_by_range<'db>(
    db: &'db dyn HirDb,
    top_mod: TopLevelMod<'db>,
    scopes: impl IntoIterator<Item = ScopeId<'db>>,
    range: parser::TextRange,
) -> Option<ItemKind<'db>> {
    let root = super::top_mod_ast(db, top_mod);
    use parser::ast::prelude::*;
    scopes.into_iter().find_map(|scope| match scope {
        ScopeId::Item(item @ ItemKind::Struct(s)) => {
            (s.origin(db).authored_range(root.syntax()) == Some(range)).then_some(item)
        }
        ScopeId::Item(item @ ItemKind::Enum(e)) => {
            let crate::span::HirOrigin::Raw(ptr) = e.origin(db) else {
                return None;
            };
            (ptr.to_node(root.syntax()).syntax().text_range() == range).then_some(item)
        }
        _ => None,
    })
}

/// The scope a quotation in `quote_top_mod` was written in, among `scopes` of
/// that module's graph: the authored block at `producer_block`, else the `mod`
/// at `producer`, else the module itself.
pub(super) fn find_producer_scope<'db>(
    db: &'db dyn HirDb,
    quote_top_mod: TopLevelMod<'db>,
    scopes: impl IntoIterator<Item = ScopeId<'db>>,
    producer: Option<parser::TextRange>,
    producer_block: Option<parser::TextRange>,
) -> ScopeId<'db> {
    use parser::ast::prelude::*;
    let root = super::top_mod_ast(db, quote_top_mod);
    let scopes: Vec<ScopeId<'db>> = scopes.into_iter().collect();
    if let Some(range) = producer_block
        && let Some(scope) = scopes.iter().copied().find(|&scope| {
            let ScopeId::Block(body, expression) = scope else {
                return false;
            };
            // A producer is authored in the quote's module; generated
            // bodies there point into other quotes.
            if body.syntax_top_mod(db) != quote_top_mod {
                return false;
            }
            let crate::span::HirOrigin::Raw(ptr) =
                body.source_map(db).expr_map.node_to_source(expression)
            else {
                return false;
            };
            let expr_node = ptr.to_node(root.syntax());
            expr_node.syntax().text_range() == range
                || parser::ast::UnsafeExpr::cast(expr_node.syntax().clone())
                    .and_then(|u| u.block())
                    .is_some_and(|b| b.syntax().text_range() == range)
        })
    {
        return scope;
    }
    if let Some(range) = producer
        && let Some(scope) = scopes.iter().copied().find(|&scope| {
            let ScopeId::Item(ItemKind::Mod(mod_)) = scope else {
                return false;
            };
            let crate::span::HirOrigin::Raw(ptr) = mod_.origin(db) else {
                return false;
            };
            ptr.to_node(root.syntax()).syntax().text_range() == range
        })
    {
        return scope;
    }
    ScopeId::Item(ItemKind::TopMod(quote_top_mod))
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
struct NodeId(u32);
entity_impl!(NodeId);

#[derive(Default)]
struct IntermediateScopeGraph<'db> {
    nodes: PrimaryMap<NodeId, (ScopeId<'db>, Scope<'db>)>,
    edges: FxHashMap<NodeId, Vec<(NodeId, EdgeKind<'db>)>>,
    unresolved_uses: FxHashSet<Use<'db>>,
    quote_mods: Vec<TopLevelMod<'db>>,
    quoted_top_mods: common::indexmap::IndexMap<ItemKind<'db>, TopLevelMod<'db>>,
    foreign_origins: Vec<(NodeId, AuthoredScope<'db>)>,
    /// Edges to scopes of another graph, each placed among the node's own
    /// edges at the number of own edges the node had when it was added.
    positioned_external: FxHashMap<NodeId, Vec<(usize, ScopeEdge<'db>)>>,
    scoped_implementations: Vec<(ScopedDeriveDemandId<'db>, ImplTrait<'db>)>,
}

impl<'db> IntermediateScopeGraph<'db> {
    fn build(
        mut self,
        top_mod: TopLevelMod<'db>,
        lower_diagnostics: Vec<LowerDiagnostic>,
        header_slots: Vec<HeaderSlot<'db>>,
    ) -> ScopeGraph<'db> {
        let foreign_origins = self
            .foreign_origins
            .iter()
            .map(|(node, producer)| (self.nodes[*node].0, *producer))
            .collect();
        // The first scope entered is the root.
        let root = self.nodes[NodeId::new(0)].0;
        let mut positioned = self.positioned_external;
        for (from_node, edges) in self.edges {
            let mut pending = positioned
                .remove(&from_node)
                .unwrap_or_default()
                .into_iter()
                .peekable();
            for (at, (dest_node, kind)) in edges.into_iter().enumerate() {
                while let Some((_, edge)) = pending.next_if(|(position, _)| *position <= at) {
                    self.nodes[from_node].1.edges.insert(edge);
                }
                let dest = self.nodes[dest_node].0;
                let edge = ScopeEdge { dest, kind };
                self.nodes[from_node].1.edges.insert(edge);
            }
            for (_, edge) in pending {
                self.nodes[from_node].1.edges.insert(edge);
            }
        }
        for (node, rest) in positioned {
            for (_, edge) in rest {
                self.nodes[node].1.edges.insert(edge);
            }
        }

        let scopes = self
            .nodes
            .into_iter()
            .map(|(_, (id, data))| (id, data))
            .collect();

        ScopeGraph {
            top_mod,
            root,
            scopes,
            unresolved_uses: self.unresolved_uses,
            lower_diagnostics,
            quote_mods: self.quote_mods,
            quoted_top_mods: self.quoted_top_mods,
            foreign_origins,
            scoped_implementations: self.scoped_implementations,
            header_slots,
        }
    }

    fn push(&mut self, scope_id: ScopeId<'db>, scope_data: Scope<'db>) -> NodeId {
        self.nodes.push((scope_id, scope_data))
    }

    fn initialize_item_scope(&mut self, db: &dyn HirDb, node: NodeId, item: ItemKind<'db>) {
        let scope_id = ScopeId::Item(item);

        let scope_data = &mut self.nodes[node];
        scope_data.0 = scope_id;
        scope_data.1.id = scope_id;
        scope_data.1.vis = item.vis(db);
    }

    fn finalize_block_scope(&mut self, node: NodeId, body: Body<'db>, block: ExprId) {
        let scope_id = ScopeId::Block(body, block);
        let scope_data = &mut self.nodes[node];
        scope_data.0 = scope_id;
        scope_data.1.id = scope_id;
        scope_data.1.vis = Visibility::Private;
    }

    fn add_lex_edge(&mut self, child: NodeId, parent: NodeId) {
        self.edges
            .entry(child)
            .or_default()
            .push((parent, EdgeKind::lex()));
    }

    fn add_edge(&mut self, from: NodeId, dest: NodeId, kind: EdgeKind<'db>) {
        self.edges.entry(from).or_default().push((dest, kind));
    }

    /// Add an edge to a scope of another graph, after the edges the node has
    /// so far and before those it gets later.
    fn add_positioned_external_edge(
        &mut self,
        from: NodeId,
        dest: ScopeId<'db>,
        kind: EdgeKind<'db>,
    ) {
        let at = self.edges.get(&from).map_or(0, Vec::len);
        self.positioned_external
            .entry(from)
            .or_default()
            .push((at, ScopeEdge { dest, kind }));
    }

    /// Add an edge to the graph that is not part of the current file.
    fn add_external_edge(&mut self, from: NodeId, dest: ScopeId<'db>, kind: EdgeKind<'db>) {
        self.nodes[from].1.edges.insert(ScopeEdge { dest, kind });
    }
}
