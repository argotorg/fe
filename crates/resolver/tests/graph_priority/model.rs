//! Differential checks use an array-based sequential model, independent of the
//! resolver's frontier, prefetch, canonicalization and worker implementations.
use std::{
    cmp::Reverse,
    sync::{
        Arc,
        atomic::{AtomicUsize, Ordering},
    },
};

use fe_resolver::{
    ResolutionHandler, Resolver,
    graph::{
        AsyncGraphResolverImpl, GraphResolutionHandler, GraphResolver, PriorityControl,
        UnresolvedNode,
    },
};

use super::{Graph, isolated, node};

#[derive(Clone, Debug)]
struct Spec {
    children: Vec<(usize, i32)>,
    changes: Vec<(usize, Option<i32>)>,
    fails: bool,
}

struct Loader {
    specs: Arc<Vec<Spec>>,
    loads: Arc<Vec<AtomicUsize>>,
}

impl Resolver for Loader {
    type Description = usize;
    type Resource = Spec;
    type Error = ();
    type Diagnostic = ();
    type Event = ();

    fn resolve<H: ResolutionHandler<Self>>(
        &mut self,
        h: &mut H,
        id: &usize,
    ) -> Result<H::Item, ()> {
        self.loads[*id].fetch_add(1, Ordering::SeqCst);
        let spec = self.specs[*id].clone();
        if spec.fails {
            Err(())
        } else {
            Ok(h.handle_resolution(id, spec))
        }
    }
}

struct Handler {
    control: PriorityControl<usize, i32>,
    trace: Vec<Result<usize, usize>>,
    final_callbacks: usize,
}

impl ResolutionHandler<Loader> for Handler {
    type Item = Vec<UnresolvedNode<i32, usize, ()>>;

    fn handle_resolution(&mut self, id: &usize, spec: Spec) -> Self::Item {
        self.trace.push(Ok(*id));
        // These calls come from the actual mutable handler, exercising same-
        // thread updates as well as changes to nodes not discovered yet.
        for (target, priority) in spec.changes {
            if let Some(priority) = priority {
                self.control.set_priority(target, priority);
            } else {
                self.control.clear_priority(&target);
            }
        }
        node(*id, &spec.children).forward_nodes
    }

    fn on_resolution_error(&mut self, id: &usize, _: ()) {
        self.trace.push(Err(*id));
    }
}

impl GraphResolutionHandler<usize, Graph> for Handler {
    type Item = Graph;
    fn handle_graph_resolution(&mut self, root: &usize, graph: Graph) -> Graph {
        assert_eq!(*root, 0);
        self.final_callbacks += 1;
        graph
    }
}

fn reference(specs: &[Spec]) -> Vec<Result<usize, usize>> {
    let mut queue = vec![0];
    let mut base = vec![i32::MIN; specs.len()];
    base[0] = 0;
    let mut overrides = vec![None; specs.len()];
    let mut done = vec![false; specs.len()];
    let mut trace = Vec::new();
    while !queue.is_empty() {
        let (index, &id) = queue
            .iter()
            .enumerate()
            .max_by_key(|&(index, &id)| (overrides[id].unwrap_or(base[id]), Reverse(index)))
            .unwrap();
        queue.remove(index);
        done[id] = true;
        if specs[id].fails {
            trace.push(Err(id));
            continue;
        }
        trace.push(Ok(id));
        for &(target, priority) in &specs[id].changes {
            overrides[target] = priority;
        }
        for &(target, priority) in &specs[id].children {
            if !done[target] {
                if !queue.contains(&target) {
                    queue.push(target);
                }
                base[target] = base[target].max(priority);
            }
        }
    }
    trace
}

fn generated(seed: u64) -> Vec<Spec> {
    // Fixed reproducible stream; no external randomness or test dependency.
    let mut state = seed + 1;
    let mut next = || {
        state = state.wrapping_mul(6364136223846793005).wrapping_add(1);
        (state >> 32) as usize
    };
    let count = 6 + next() % 7;
    (0..count)
        .map(|id| {
            let mut children = Vec::new();
            for _ in 0..(next() % 6) {
                children.push((next() % count, (next() % 7) as i32 - 3));
            }
            if id == 0 {
                children.extend([(1, 0), (2, 0), (3, -1)]);
            }
            let changes = (0..3)
                .map(|_| {
                    let target = next() % count;
                    let priority = if next() % 3 == 0 {
                        None
                    } else {
                        Some((next() % 9) as i32 - 4)
                    };
                    (target, priority)
                })
                .collect();
            Spec {
                children,
                changes,
                fails: next() % 7 == 0,
            }
        })
        .collect()
}

#[test]
fn generated_graphs_match_reference_priority_order() {
    isolated(
        "model::generated_graphs_match_reference_priority_order",
        || {
            for seed in 0..128 {
                let specs = Arc::new(generated(seed));
                let expected_trace = reference(&specs);
                let successful: Vec<_> = expected_trace
                    .iter()
                    .filter_map(|entry| entry.as_ref().ok().copied())
                    .collect();
                let mut expected_edges = Vec::new();
                for &id in &successful {
                    for &(target, _) in &specs[id].children {
                        if successful.contains(&target) {
                            expected_edges.push((id, target));
                        }
                    }
                }
                expected_edges.sort_unstable();
                for workers in 0..=6 {
                    let loads: Arc<Vec<_>> =
                        Arc::new((0..specs.len()).map(|_| AtomicUsize::new(0)).collect());
                    let loader_specs = specs.clone();
                    let loader_counts = loads.clone();
                    let mut resolver = AsyncGraphResolverImpl::new(move || Loader {
                        specs: loader_specs.clone(),
                        loads: loader_counts.clone(),
                    })
                    .with_max_concurrency(workers);
                    let mut handler = Handler {
                        control: resolver.priority_control(),
                        trace: Vec::new(),
                        final_callbacks: 0,
                    };
                    let graph = resolver.graph_resolve(&mut handler, &0);
                    assert_eq!(
                        handler.trace, expected_trace,
                        "seed={seed}, workers={workers}, specs={specs:?}"
                    );
                    for (id, count) in loads.iter().enumerate() {
                        let visited = expected_trace
                            .iter()
                            .any(|entry| *entry == Ok(id) || *entry == Err(id));
                        assert_eq!(
                            count.load(Ordering::SeqCst),
                            usize::from(visited),
                            "load count: seed={seed}, workers={workers}, node={id}"
                        );
                    }
                    if successful.is_empty() {
                        assert!(graph.is_err());
                        assert_eq!(handler.final_callbacks, 0);
                        continue;
                    }
                    assert_eq!(handler.final_callbacks, 1);
                    let graph = graph.unwrap();
                    assert_eq!(
                        graph.node_weights().copied().collect::<Vec<_>>(),
                        successful
                    );
                    let mut edges: Vec<_> = graph
                        .edge_indices()
                        .map(|edge| {
                            let (a, b) = graph.edge_endpoints(edge).unwrap();
                            (graph[a], graph[b])
                        })
                        .collect();
                    edges.sort_unstable();
                    assert_eq!(
                        edges, expected_edges,
                        "edges: seed={seed}, workers={workers}"
                    );
                }
            }
        },
    );
}
