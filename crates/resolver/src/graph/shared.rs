//! Shared graph contracts and bookkeeping for both resolver implementations.

use std::{collections::HashMap, fmt};

use indexmap::IndexMap;

use super::{DiGraph, NodeIndex};
use crate::Resolver;

/// Default maximum number of concurrent resource loads.
pub const DEFAULT_MAX_CONCURRENCY: usize = 4;

pub(super) type BackEdges<E> = Vec<(NodeIndex, E)>;
pub(super) type UnresolvedMap<D, P, E> = IndexMap<D, (P, BackEdges<E>)>;

#[derive(Debug, Clone)]
pub struct GraphNodeOutcome<P, D, E> {
    /// The canonical node description to use in the resolved graph.
    pub canonical_description: D,
    /// Any additional descriptions that should be treated as aliases of `canonical_description`.
    pub aliases: Vec<D>,
    /// The forward edges for the node.
    pub forward_nodes: Vec<UnresolvedNode<P, D, E>>,
}

pub trait GraphNodeResolution<P, D, E, Err> {
    fn into_outcome(self, original: &D) -> Result<GraphNodeOutcome<P, D, E>, Err>;
}

impl<P, D, E, Err> GraphNodeResolution<P, D, E, Err> for Vec<UnresolvedNode<P, D, E>>
where
    D: Clone,
{
    fn into_outcome(self, original: &D) -> Result<GraphNodeOutcome<P, D, E>, Err> {
        Ok(GraphNodeOutcome {
            canonical_description: original.clone(),
            aliases: Vec::new(),
            forward_nodes: self,
        })
    }
}

impl<P, D, E, Err> GraphNodeResolution<P, D, E, Err> for GraphNodeOutcome<P, D, E> {
    fn into_outcome(self, _original: &D) -> Result<GraphNodeOutcome<P, D, E>, Err> {
        Ok(self)
    }
}

impl<P, D, E, Err> GraphNodeResolution<P, D, E, Err> for Result<GraphNodeOutcome<P, D, E>, Err> {
    fn into_outcome(self, _original: &D) -> Result<GraphNodeOutcome<P, D, E>, Err> {
        self
    }
}

pub trait GraphResolutionHandler<D, R> {
    type Item;

    fn handle_graph_resolution(&mut self, description: &D, resource: R) -> Self::Item;
}

pub trait GraphResolver<NR, H, E>: Sized
where
    NR: Resolver,
    H: GraphResolutionHandler<NR::Description, DiGraph<NR::Description, E>>
        + crate::ResolutionHandler<NR>,
    <H as crate::ResolutionHandler<NR>>::Item:
        GraphNodeResolution<Self::Priority, NR::Description, E, NR::Error>,
    NR::Description: Eq + std::hash::Hash + Clone,
    E: Clone,
{
    type Priority: Ord + Clone + Default;

    #[allow(clippy::type_complexity)]
    fn graph_resolve(
        &mut self,
        handler: &mut H,
        root_node: &NR::Description,
    ) -> Result<
        <H as GraphResolutionHandler<NR::Description, DiGraph<NR::Description, E>>>::Item,
        UnresolvableRootNode,
    >;
}

#[derive(Debug)]
pub struct UnresolvableNode<N, E>(pub N, pub E);

#[derive(Debug)]
pub struct UnresolvableRootNode;

#[derive(Debug, Clone)]
pub struct UnresolvedNode<P, D, E> {
    pub priority: P,
    pub description: D,
    pub edge: E,
}

impl<N, E> fmt::Display for UnresolvableNode<N, E>
where
    N: fmt::Display,
    E: fmt::Display,
{
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        write!(f, "Unresolvable node '{}': {}", self.0, self.1)
    }
}

impl<N, E> std::error::Error for UnresolvableNode<N, E>
where
    N: fmt::Debug + fmt::Display,
    E: fmt::Debug + fmt::Display + std::error::Error + 'static,
{
    fn source(&self) -> Option<&(dyn std::error::Error + 'static)> {
        Some(&self.1)
    }
}

impl fmt::Display for UnresolvableRootNode {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        write!(f, "Root node is unresolvable")
    }
}

impl std::error::Error for UnresolvableRootNode {}

pub(super) fn take_highest_priority<D, E, P>(
    unresolved_nodes: &mut UnresolvedMap<D, P, E>,
) -> Option<(D, P, BackEdges<E>)>
where
    P: Ord + Clone,
{
    let mut best_index = None;
    let mut best_priority: Option<P> = None;

    for (index, (_description, (priority, _))) in unresolved_nodes.iter().enumerate() {
        let should_replace = match &best_priority {
            None => true,
            Some(current_best) => priority > current_best,
        };

        if should_replace {
            best_priority = Some(priority.clone());
            best_index = Some(index);
        }
    }

    best_index.and_then(|index| {
        unresolved_nodes
            .shift_remove_index(index)
            .map(|(description, (priority, back_nodes))| (description, priority, back_nodes))
    })
}

pub(super) fn canonicalize_description<D>(description: &D, aliases: &mut HashMap<D, D>) -> D
where
    D: Eq + std::hash::Hash + Clone,
{
    let mut current = description.clone();
    let mut chain = Vec::new();
    while let Some(next) = aliases.get(&current).cloned() {
        if next == current {
            break;
        }
        chain.push(current);
        current = next;
    }
    for link in chain {
        aliases.insert(link, current.clone());
    }
    current
}

pub(super) fn attach_back_edges<D, E, P>(
    graph: &mut DiGraph<D, E>,
    nodes: &IndexMap<D, NodeIndex>,
    unresolved_nodes: &mut UnresolvedMap<D, P, E>,
    unresolvable_nodes: &mut IndexMap<D, BackEdges<E>>,
    description: D,
    priority: P,
    back_edges: BackEdges<E>,
) where
    D: Eq + std::hash::Hash + Clone,
    E: Clone,
    P: Ord + Clone,
{
    if let Some(&existing_index) = nodes.get(&description) {
        for (back_node_index, back_edge) in back_edges {
            graph.add_edge(back_node_index, existing_index, back_edge);
        }
        return;
    }

    if unresolvable_nodes.contains_key(&description) {
        unresolvable_nodes
            .entry(description)
            .or_default()
            .extend(back_edges);
        return;
    }

    if let Some((existing_priority, existing_back_edges)) = unresolved_nodes.get_mut(&description) {
        if priority > *existing_priority {
            *existing_priority = priority;
        }
        existing_back_edges.extend(back_edges);
    } else {
        unresolved_nodes.insert(description, (priority, back_edges));
    }
}

/// The graph and its discovery frontier. Both schedulers use the same rules for
/// canonicalization, edge attachment, handler failures and completed outcomes.
pub(super) struct GraphState<D, E, P> {
    graph: DiGraph<D, E>,
    pub(super) nodes: IndexMap<D, NodeIndex>,
    pub(super) unresolved: UnresolvedMap<D, P, E>,
    unresolvable: IndexMap<D, BackEdges<E>>,
    pub(super) aliases: HashMap<D, D>,
}

impl<D, E, P> GraphState<D, E, P>
where
    D: Eq + std::hash::Hash + Clone,
    E: Clone,
    P: Ord + Clone,
{
    pub(super) fn new(root: D) -> Self
    where
        P: Default,
    {
        Self {
            graph: DiGraph::default(),
            nodes: IndexMap::new(),
            unresolved: IndexMap::from([(root, (P::default(), Vec::new()))]),
            unresolvable: IndexMap::new(),
            aliases: HashMap::new(),
        }
    }

    /// Attach edges immediately if this discovery is already resolved or aliased.
    /// Otherwise return the incoming edges to attach after the resource is applied.
    pub(super) fn begin(
        &mut self,
        description: &D,
        priority: P,
        back_edges: BackEdges<E>,
    ) -> Option<BackEdges<E>> {
        let canonical = canonicalize_description(description, &mut self.aliases);
        if canonical != *description {
            attach_back_edges(
                &mut self.graph,
                &self.nodes,
                &mut self.unresolved,
                &mut self.unresolvable,
                canonical,
                priority,
                back_edges,
            );
            return None;
        }
        if let Some(&index) = self.nodes.get(&canonical) {
            for (back_node, edge) in back_edges {
                self.graph.add_edge(back_node, index, edge);
            }
            return None;
        }
        Some(back_edges)
    }

    pub(super) fn apply<NR, H>(
        &mut self,
        handler: &mut H,
        description: D,
        back_edges: BackEdges<E>,
        resolution: Result<H::Item, NR::Error>,
    ) where
        NR: Resolver<Description = D>,
        H: crate::ResolutionHandler<NR>,
        H::Item: GraphNodeResolution<P, D, E, NR::Error>,
    {
        let outcome = match resolution {
            Ok(item) => item.into_outcome(&description).inspect_err(|_| {
                tracing::warn!(target: "resolver", "Node handler reported failure");
            }),
            Err(error) => {
                tracing::warn!(target: "resolver", "Failed to resolve node");
                Err(error)
            }
        };
        let outcome = match outcome {
            Ok(outcome) => outcome,
            Err(error) => {
                handler.on_resolution_error(&description, error);
                self.unresolvable
                    .entry(description)
                    .or_default()
                    .extend(back_edges);
                return;
            }
        };
        tracing::info!(target: "resolver", "Successfully resolved node");
        let canonical = canonicalize_description(&outcome.canonical_description, &mut self.aliases);
        if canonical != description {
            self.aliases.insert(description, canonical.clone());
        }
        for alias in outcome.aliases {
            self.aliases.insert(alias, canonical.clone());
        }
        let index = if let Some(&index) = self.nodes.get(&canonical) {
            index
        } else {
            let index = self.graph.add_node(canonical.clone());
            self.nodes.insert(canonical, index);
            index
        };
        for (back_node, edge) in back_edges {
            self.graph.add_edge(back_node, index, edge);
        }
        for UnresolvedNode {
            priority,
            description,
            edge,
        } in outcome.forward_nodes
        {
            let description = canonicalize_description(&description, &mut self.aliases);
            attach_back_edges(
                &mut self.graph,
                &self.nodes,
                &mut self.unresolved,
                &mut self.unresolvable,
                description,
                priority,
                vec![(index, edge)],
            );
        }
    }

    pub(super) fn finish<H>(
        mut self,
        handler: &mut H,
        root: &D,
    ) -> Result<H::Item, UnresolvableRootNode>
    where
        H: GraphResolutionHandler<D, DiGraph<D, E>>,
    {
        if self.graph.node_count() == 0 {
            tracing::warn!(target: "resolver", "Graph resolution failed: root node is unresolvable");
            Err(UnresolvableRootNode)
        } else {
            tracing::info!(target: "resolver", "Graph resolution completed successfully with {} nodes", self.graph.node_count());
            let root = canonicalize_description(root, &mut self.aliases);
            Ok(handler.handle_graph_resolution(&root, self.graph))
        }
    }
}
