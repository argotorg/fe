//! Manual timing check for overlapping resource waits. No network or compiler work.
#![cfg(not(target_arch = "wasm32"))]
#![allow(clippy::print_stdout)]

use std::{
    convert::Infallible,
    sync::Arc,
    thread,
    time::{Duration, Instant},
};

use fe_resolver::{
    ResolutionHandler, Resolver,
    graph::{
        AsyncGraphResolverImpl, DiGraph, GraphResolutionHandler, GraphResolver, GraphResolverImpl,
        UnresolvedNode,
    },
};

const NODES: usize = 16;
const CONFIGURATIONS: [Option<usize>; 6] = [None, Some(2), Some(3), Some(4), Some(5), Some(6)];
const DELAY: Duration = Duration::from_millis(50);
const SAMPLES: usize = 5;

type Graph = DiGraph<usize, ()>;

struct DelayedResolver(Arc<Vec<Vec<usize>>>);

impl Resolver for DelayedResolver {
    type Description = usize;
    type Resource = Vec<usize>;
    type Error = Infallible;
    type Diagnostic = ();
    type Event = ();

    fn resolve<H: ResolutionHandler<Self>>(
        &mut self,
        handler: &mut H,
        description: &usize,
    ) -> Result<H::Item, Infallible> {
        // The root only discovers the workload. All other nodes perform the
        // same controlled wait, representing a blocking resource fetch.
        if *description != 0 {
            thread::sleep(DELAY);
        }
        Ok(handler.handle_resolution(description, self.0[*description].clone()))
    }
}

struct Handler;

impl ResolutionHandler<DelayedResolver> for Handler {
    type Item = Vec<UnresolvedNode<(), usize, ()>>;

    fn handle_resolution(&mut self, _: &usize, children: Vec<usize>) -> Self::Item {
        children
            .into_iter()
            .map(|description| UnresolvedNode {
                priority: (),
                description,
                edge: (),
            })
            .collect()
    }
}

impl GraphResolutionHandler<usize, Graph> for Handler {
    type Item = Graph;

    fn handle_graph_resolution(&mut self, _: &usize, graph: Graph) -> Graph {
        graph
    }
}

fn measure(nodes: &Arc<Vec<Vec<usize>>>, workers: Option<usize>) -> (Duration, Graph) {
    let started = Instant::now();
    let graph = if let Some(workers) = workers {
        let nodes = nodes.clone();
        AsyncGraphResolverImpl::new(move || DelayedResolver(nodes.clone()))
            .with_max_concurrency(workers)
            .graph_resolve(&mut Handler, &0)
            .unwrap()
    } else {
        GraphResolverImpl::new(DelayedResolver(nodes.clone()))
            .graph_resolve(&mut Handler, &0)
            .unwrap()
    };
    // Includes resolver setup, worker startup/shutdown, and graph construction.
    (started.elapsed(), graph)
}

fn validate(graph: &Graph, nodes: &[Vec<usize>]) {
    assert_eq!(
        graph.node_weights().copied().collect::<Vec<_>>(),
        (0..=NODES).collect::<Vec<_>>()
    );
    let actual: Vec<_> = graph
        .edge_indices()
        .map(|edge| {
            let (a, b) = graph.edge_endpoints(edge).unwrap();
            (graph[a], graph[b])
        })
        .collect();
    let expected: Vec<_> = nodes
        .iter()
        .enumerate()
        .flat_map(|(a, children)| children.iter().map(move |&b| (a, b)))
        .collect();
    assert_eq!(actual, expected);
}

fn median_ms(samples: &mut [Duration]) -> f64 {
    samples.sort();
    samples[samples.len() / 2].as_secs_f64() * 1000.0
}

#[test]
#[ignore = "manual timing validation; run with --ignored --nocapture"]
fn compare_sync_and_concurrent_resolution_timing() {
    println!(
        "{NODES} delayed nodes; {} ms/node; 2–6 workers; {SAMPLES} samples",
        DELAY.as_millis()
    );
    println!("Controlled blocking waits, not a real Git/network benchmark. No timing assertions.");
    for shape in ["independent", "chain"] {
        let nodes = Arc::new(
            (0..=NODES)
                .map(|i| {
                    if shape == "independent" {
                        if i == 0 {
                            (1..=NODES).collect()
                        } else {
                            Vec::new()
                        }
                    } else if i < NODES {
                        vec![i + 1]
                    } else {
                        Vec::new()
                    }
                })
                .collect::<Vec<_>>(),
        );

        // Warm every configuration once, then rotate the first configuration
        // each round so synchronous and concurrent samples are interleaved.
        for workers in CONFIGURATIONS {
            validate(&measure(&nodes, workers).1, &nodes);
        }
        let mut samples: [Vec<Duration>; CONFIGURATIONS.len()] = Default::default();
        for sample in 0..SAMPLES {
            for offset in 0..CONFIGURATIONS.len() {
                let index = (sample + offset) % CONFIGURATIONS.len();
                let workers = CONFIGURATIONS[index];
                let (elapsed, graph) = measure(&nodes, workers);
                validate(&graph, &nodes);
                samples[index].push(elapsed);
                println!(
                    "{shape} sample {} workers={workers:?}: {:.2} ms",
                    sample + 1,
                    elapsed.as_secs_f64() * 1000.0
                );
            }
        }
        for (workers, mut samples) in CONFIGURATIONS.into_iter().zip(samples) {
            let waves = if shape == "chain" {
                NODES
            } else {
                NODES.div_ceil(workers.unwrap_or(1))
            };
            let expected_ms = waves as u128 * DELAY.as_millis();
            let median = median_ms(&mut samples);
            println!(
                "{shape} workers={workers:?}: expected {expected_ms} ms, median {median:.2} ms"
            );
        }
    }
}
