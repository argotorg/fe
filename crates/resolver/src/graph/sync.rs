//! Synchronous resource loading and priority-ordered graph construction.

use std::marker::PhantomData;

use super::{
    DiGraph, GraphNodeResolution, GraphResolutionHandler, GraphResolver, UnresolvableRootNode,
    shared::{GraphState, take_highest_priority},
};
use crate::Resolver;

impl<NR, H, E, P> GraphResolver<NR, H, E> for GraphResolverImpl<NR, H, E, P>
where
    NR: Resolver,
    H: GraphResolutionHandler<NR::Description, DiGraph<NR::Description, E>>
        + crate::ResolutionHandler<NR>,
    <H as crate::ResolutionHandler<NR>>::Item:
        GraphNodeResolution<P, NR::Description, E, NR::Error>,
    NR::Description: Eq + std::hash::Hash + Clone,
    E: Clone,
    P: Ord + Clone + Default,
{
    type Priority = P;

    fn graph_resolve(
        &mut self,
        handler: &mut H,
        root_node: &NR::Description,
    ) -> Result<
        <H as GraphResolutionHandler<NR::Description, DiGraph<NR::Description, E>>>::Item,
        UnresolvableRootNode,
    > {
        tracing::info!(target: "resolver", "Starting graph resolution");

        let mut state = GraphState::new(root_node.clone());
        while let Some((description, priority, back_edges)) =
            take_highest_priority(&mut state.unresolved)
        {
            let Some(back_edges) = state.begin(&description, priority, back_edges) else {
                continue;
            };
            tracing::info!(target: "resolver", "Resolving node");
            let resolution = self.node_resolver.resolve(handler, &description);
            state.apply::<NR, H>(handler, description, back_edges, resolution);
        }
        state.finish(handler, root_node)
    }
}

impl<NR, H, E, P> Default for GraphResolverImpl<NR, H, E, P>
where
    NR: Resolver + Default,
{
    fn default() -> Self {
        Self {
            node_resolver: NR::default(),
            _handler: PhantomData,
            _edge: PhantomData,
            _priority: PhantomData,
        }
    }
}

pub struct GraphResolverImpl<NR: Resolver, H, E, P> {
    pub node_resolver: NR,
    pub _handler: PhantomData<H>,
    pub _edge: PhantomData<E>,
    pub _priority: PhantomData<P>,
}

impl<NR, H, E, P> GraphResolverImpl<NR, H, E, P>
where
    NR: Resolver,
{
    pub fn new(node_resolver: NR) -> Self {
        Self {
            node_resolver,
            _handler: PhantomData,
            _edge: PhantomData,
            _priority: PhantomData,
        }
    }
}
