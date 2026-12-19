//! Graph resolution with synchronous and concurrent resource loading.

#[cfg(not(target_arch = "wasm32"))]
mod concurrent;
#[cfg(not(target_arch = "wasm32"))]
mod loading;
mod shared;
mod sync;

pub use petgraph;
pub use petgraph::graph::{DiGraph, NodeIndex};

#[cfg(not(target_arch = "wasm32"))]
pub use concurrent::{AsyncGraphResolverImpl, PriorityControl};
pub use shared::{
    DEFAULT_MAX_CONCURRENCY, GraphNodeOutcome, GraphNodeResolution, GraphResolutionHandler,
    GraphResolver, UnresolvableNode, UnresolvableRootNode, UnresolvedNode,
};
pub use sync::GraphResolverImpl;
