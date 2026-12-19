//! Live-priority tests use explicit gates, never elapsed-time ordering assertions.
#![cfg(not(target_arch = "wasm32"))]

use std::{
    collections::HashSet,
    rc::Rc,
    sync::{Arc, Mutex, mpsc},
    thread::{self, JoinHandle},
    time::{Duration, Instant},
};

use fe_resolver::{
    ResolutionHandler, Resolver,
    graph::{
        AsyncGraphResolverImpl, DiGraph, GraphNodeOutcome, GraphResolutionHandler, GraphResolver,
        PriorityControl, UnresolvableRootNode, UnresolvedNode,
    },
};

#[path = "graph_priority/model.rs"]
mod model;

const WATCHDOG: Duration = Duration::from_secs(5);
type Graph = DiGraph<usize, ()>;
type Outcome = GraphNodeOutcome<i32, usize, ()>;

fn node(id: usize, children: &[(usize, i32)]) -> Outcome {
    Outcome {
        canonical_description: id,
        aliases: Vec::new(),
        forward_nodes: children
            .iter()
            .map(|&(description, priority)| UnresolvedNode {
                description,
                priority,
                edge: (),
            })
            .collect(),
    }
}

#[derive(Clone, Copy, Debug, Eq, PartialEq)]
enum Event {
    Started(usize),
    Loaded(usize),
    Applied(usize),
    Failed(usize),
}

struct Loader {
    nodes: Arc<Vec<Outcome>>,
    gates: Arc<Vec<Mutex<mpsc::Receiver<()>>>>,
    events: mpsc::Sender<Event>,
    failures: Arc<HashSet<usize>>,
}

impl Resolver for Loader {
    type Description = usize;
    type Resource = Outcome;
    type Error = &'static str;
    type Diagnostic = ();
    type Event = ();

    fn resolve<H: ResolutionHandler<Self>>(
        &mut self,
        handler: &mut H,
        id: &usize,
    ) -> Result<H::Item, Self::Error> {
        self.events.send(Event::Started(*id)).unwrap();
        self.gates[*id]
            .lock()
            .unwrap()
            .recv_timeout(WATCHDOG)
            .expect("load gate timed out");
        self.events.send(Event::Loaded(*id)).unwrap();
        if self.failures.contains(id) {
            Err("load failed")
        } else {
            Ok(handler.handle_resolution(id, self.nodes[*id].clone()))
        }
    }
}

struct Handler {
    events: mpsc::Sender<Event>,
    gates: Vec<Option<mpsc::Receiver<()>>>,
    // Live priority control must not require the handler to become Send.
    local: Rc<()>,
}

impl ResolutionHandler<Loader> for Handler {
    type Item = Outcome;

    fn handle_resolution(&mut self, id: &usize, outcome: Outcome) -> Outcome {
        assert_eq!(Rc::strong_count(&self.local), 1);
        self.events.send(Event::Applied(*id)).unwrap();
        if let Some(gate) = &self.gates[*id] {
            gate.recv_timeout(WATCHDOG).expect("handler gate timed out");
        }
        outcome
    }

    fn on_resolution_error(&mut self, id: &usize, _: &'static str) {
        self.events.send(Event::Failed(*id)).unwrap();
    }
}

impl GraphResolutionHandler<usize, Graph> for Handler {
    type Item = Graph;

    fn handle_graph_resolution(&mut self, _: &usize, graph: Graph) -> Graph {
        graph
    }
}

struct Run {
    control: PriorityControl<usize, i32>,
    loads: Vec<mpsc::Sender<()>>,
    handlers: Vec<mpsc::Sender<()>>,
    events: mpsc::Receiver<Event>,
    seen: Vec<Event>,
    thread: Option<JoinHandle<Result<Graph, UnresolvableRootNode>>>,
    workers: usize,
}

impl Run {
    fn new(
        workers: usize,
        nodes: Vec<Outcome>,
        held_handlers: &[usize],
        failures: &[usize],
    ) -> Self {
        let (loads, gates): (Vec<_>, Vec<_>) = (0..nodes.len())
            .map(|_| {
                let (tx, rx) = mpsc::channel();
                (tx, Mutex::new(rx))
            })
            .unzip();
        let (handlers, handler_gates): (Vec<_>, Vec<_>) = (0..nodes.len())
            .map(|id| {
                let (tx, rx) = mpsc::channel();
                (tx, held_handlers.contains(&id).then_some(rx))
            })
            .unzip();
        let (tx, events) = mpsc::channel();
        let worker_tx = tx.clone();
        let nodes = Arc::new(nodes);
        let gates = Arc::new(gates);
        let failures = Arc::new(failures.iter().copied().collect::<HashSet<_>>());
        let (control_tx, control_rx) = mpsc::channel();
        let thread = thread::spawn(move || {
            let mut resolver = AsyncGraphResolverImpl::new(move || Loader {
                nodes: nodes.clone(),
                gates: gates.clone(),
                events: worker_tx.clone(),
                failures: failures.clone(),
            })
            .with_max_concurrency(workers);
            control_tx.send(resolver.priority_control()).unwrap();
            resolver.graph_resolve(
                &mut Handler {
                    events: tx,
                    gates: handler_gates,
                    local: Rc::default(),
                },
                &0,
            )
        });
        Self {
            control: control_rx.recv_timeout(WATCHDOG).unwrap(),
            loads,
            handlers,
            events,
            seen: Vec::new(),
            thread: Some(thread),
            workers,
        }
    }

    fn release(&self, id: usize) {
        self.loads[id].send(()).unwrap();
    }

    fn await_event(&mut self, expected: Event) {
        while !self.seen.contains(&expected) {
            self.seen.push(
                self.events
                    .recv_timeout(WATCHDOG)
                    .unwrap_or_else(|_| panic!("waiting for {expected:?}; saw {:?}", self.seen)),
            );
        }
    }

    fn release_all(&self) {
        for gate in self.loads.iter().chain(&self.handlers) {
            let _ = gate.send(());
        }
    }

    fn finish(mut self, expected_order: &[usize], expected_errors: &[usize]) -> Graph {
        self.release_all();
        let graph = self.thread.take().unwrap().join().unwrap().unwrap();
        self.seen.extend(self.events.try_iter());
        let actual: Vec<_> = self
            .seen
            .iter()
            .filter_map(|event| match event {
                Event::Applied(id) => Some(*id),
                _ => None,
            })
            .collect();
        assert_eq!(actual, expected_order);
        let errors: Vec<_> = self
            .seen
            .iter()
            .filter_map(|event| match event {
                Event::Failed(id) => Some(*id),
                _ => None,
            })
            .collect();
        assert_eq!(errors, expected_errors);
        let mut active = HashSet::new();
        let mut loaded = HashSet::new();
        for event in &self.seen {
            match event {
                Event::Started(id) => {
                    assert!(loaded.insert(*id), "node {id} loaded twice");
                    active.insert(*id);
                    assert!(active.len() <= self.workers, "worker bound exceeded");
                }
                Event::Loaded(id) => assert!(active.remove(id)),
                _ => (),
            }
        }
        assert!(active.is_empty());
        graph
    }
}

impl Drop for Run {
    fn drop(&mut self) {
        self.release_all();
        if let Some(thread) = self.thread.take() {
            let _ = thread.join();
        }
    }
}

// A missed wakeup must fail, not hang cargo test. Timeouts are watchdogs only;
// every assertion about scheduling uses a gate or an observed event.
fn isolated(name: &str, test: impl FnOnce()) {
    const CHILD: &str = "FE_GRAPH_PRIORITY_TEST";
    if std::env::var(CHILD).as_deref() == Ok(name) {
        test();
        return;
    }
    let mut child = std::process::Command::new(std::env::current_exe().unwrap())
        .args(["--exact", name, "--nocapture"])
        .env(CHILD, name)
        .spawn()
        .unwrap();
    let deadline = Instant::now() + Duration::from_secs(15);
    loop {
        if let Some(status) = child.try_wait().unwrap() {
            assert!(status.success(), "{name} failed");
            break;
        }
        if Instant::now() >= deadline {
            child.kill().unwrap();
            child.wait().unwrap();
            panic!("{name} hung");
        }
        thread::sleep(Duration::from_millis(10));
    }
}

#[test]
fn promotion_applies_finished_sibling_and_discovers_child_before_slow_node() {
    isolated(
        "promotion_applies_finished_sibling_and_discovers_child_before_slow_node",
        || {
            for workers in 2..=6 {
                let mut run = Run::new(
                    workers,
                    vec![
                        node(0, &[(1, 0), (2, 0)]),
                        node(1, &[]),
                        node(2, &[(3, 0)]),
                        node(3, &[]),
                    ],
                    &[],
                    &[],
                );
                // Priorities can be registered before the child is discovered.
                run.control.set_priority(3, 10);
                run.control.set_priority(999, 100); // Must not create a node.
                run.release(0);
                run.await_event(Event::Started(1));
                run.await_event(Event::Started(2));
                run.release(2);
                run.await_event(Event::Loaded(2));
                run.control.clone().set_priority(2, 10);
                run.await_event(Event::Applied(2));
                run.await_event(Event::Started(3));
                run.release(3);
                run.await_event(Event::Applied(3));
                assert!(!run.seen.contains(&Event::Loaded(1)));
                run.control.set_priority(2, 100); // Already applied: no rerun.
                let graph = run.finish(&[0, 2, 3, 1], &[]);
                assert_eq!(graph.node_count(), 4);
                assert_eq!(graph.edge_count(), 3);
            }
        },
    );
}

#[test]
fn queued_promotion_gets_next_free_worker_without_preempting_loads() {
    isolated(
        "queued_promotion_gets_next_free_worker_without_preempting_loads",
        || {
            for workers in 2..=6 {
                let target = workers + 2;
                let children: Vec<_> = (1..=target).map(|id| (id, 0)).collect();
                let mut nodes = vec![node(0, &children)];
                nodes.extend((1..=target).map(|id| node(id, &[])));
                let mut run = Run::new(workers, nodes, &[], &[]);
                run.release(0);
                for id in 1..=workers {
                    run.await_event(Event::Started(id));
                }
                run.control.set_priority(target, 10);
                run.release(2);
                run.await_event(Event::Started(target));
                assert!(!run.seen.contains(&Event::Started(workers + 1)));
                assert!(!run.seen.contains(&Event::Loaded(1)));
                run.release(target);
                run.await_event(Event::Applied(target));
                let mut expected = vec![0, target];
                expected.extend(1..target);
                let graph = run.finish(&expected, &[]);
                assert_eq!(graph.node_count(), target + 1);
                assert_eq!(graph.edge_count(), target);
            }
        },
    );
}

#[test]
fn demotion_reselects_while_the_old_highest_priority_is_running() {
    isolated(
        "demotion_reselects_while_the_old_highest_priority_is_running",
        || {
            for workers in 2..=6 {
                let mut run = Run::new(
                    workers,
                    vec![node(0, &[(1, 0), (2, 0)]), node(1, &[]), node(2, &[])],
                    &[],
                    &[],
                );
                run.release(0);
                run.await_event(Event::Started(1));
                run.await_event(Event::Started(2));
                run.release(2);
                run.await_event(Event::Loaded(2));
                run.control.set_priority(1, -1);
                run.await_event(Event::Applied(2));
                assert!(!run.seen.contains(&Event::Loaded(1)));
                run.finish(&[0, 2, 1], &[]);
            }
        },
    );
}

#[test]
fn clearing_override_restores_base_priority_and_ties_keep_discovery_order() {
    isolated(
        "clearing_override_restores_base_priority_and_ties_keep_discovery_order",
        || {
            for workers in 2..=6 {
                let mut run = Run::new(
                    workers,
                    vec![
                        node(0, &[(1, 5), (2, 4), (3, 3)]),
                        node(1, &[]),
                        node(2, &[]),
                        node(3, &[]),
                    ],
                    &[0],
                    &[],
                );
                run.control.set_priority(1, 10);
                run.control.set_priority(2, 10);
                run.control.set_priority(3, 20);
                run.control.set_priority(3, -20);
                run.control.clear_priority(&3);
                run.release(0);
                run.await_event(Event::Applied(0));
                run.handlers[0].send(()).unwrap();
                run.await_event(Event::Started(1));
                run.await_event(Event::Started(2));
                run.release(2);
                run.await_event(Event::Loaded(2));
                run.control.clear_priority(&1);
                run.await_event(Event::Applied(2));
                assert!(!run.seen.contains(&Event::Loaded(1)));
                // Base 5 must beat node 3's base 3 after the override is cleared.
                run.finish(&[0, 2, 1, 3], &[]);
            }
        },
    );
}

#[test]
fn updates_during_handler_are_seen_next_and_equal_priorities_are_stable() {
    isolated(
        "updates_during_handler_are_seen_next_and_equal_priorities_are_stable",
        || {
            for workers in 2..=6 {
                let mut run = Run::new(
                    workers,
                    vec![
                        node(0, &[(1, 0), (2, 0), (3, 0)]),
                        node(1, &[]),
                        node(2, &[]),
                        node(3, &[]),
                    ],
                    &[0],
                    &[],
                );
                run.release(0);
                run.await_event(Event::Applied(0));
                run.control.set_priority(3, 9);
                run.control.set_priority(2, 9);
                run.release_all();
                // Update order 3,2 must not replace discovery order 2,3 for ties.
                run.finish(&[0, 2, 3, 1], &[]);
            }
        },
    );
}

#[test]
fn promoted_failure_reports_once_and_resolution_continues() {
    isolated(
        "promoted_failure_reports_once_and_resolution_continues",
        || {
            for workers in 2..=6 {
                let mut run = Run::new(
                    workers,
                    vec![node(0, &[(1, 0), (2, 0)]), node(1, &[]), node(2, &[])],
                    &[],
                    &[2],
                );
                run.release(0);
                run.await_event(Event::Started(1));
                run.await_event(Event::Started(2));
                run.control.set_priority(2, 10);
                run.release(2);
                run.await_event(Event::Failed(2));
                run.control.set_priority(2, 100);
                let graph = run.finish(&[0, 1], &[2]);
                assert_eq!(graph.node_count(), 2);
                assert_eq!(graph.edge_count(), 1);
            }
        },
    );
}

#[test]
fn promoted_alias_does_not_wait_for_or_replay_redundant_load() {
    isolated(
        "promoted_alias_does_not_wait_for_or_replay_redundant_load",
        || {
            for workers in 2..=6 {
                let mut aliased = node(2, &[]);
                aliased.aliases.push(3);
                let mut run = Run::new(
                    workers,
                    vec![
                        node(0, &[(1, 0), (2, 0), (3, 0), (4, 0)]),
                        node(1, &[]),
                        aliased,
                        node(3, &[]),
                        node(4, &[]),
                    ],
                    &[],
                    &[3],
                );
                run.release(0);
                run.await_event(Event::Started(1));
                run.await_event(Event::Started(2));
                run.control.set_priority(2, 10);
                run.release(2);
                run.await_event(Event::Applied(2));
                run.control.set_priority(3, 100);
                run.control.set_priority(4, 20);
                run.await_event(Event::Started(4));
                run.release(4);
                run.await_event(Event::Applied(4));
                assert!(!run.seen.contains(&Event::Loaded(1)));
                assert!(!run.seen.contains(&Event::Loaded(3)));
                let graph = run.finish(&[0, 2, 4, 1], &[]);
                assert_eq!(graph.node_count(), 4);
                assert_eq!(graph.edge_count(), 4);
                assert_eq!(graph.node_weights().filter(|&&id| id == 3).count(), 0);
            }
        },
    );
}

#[test]
fn handles_share_overrides_across_calls_until_cleared() {
    isolated("handles_share_overrides_across_calls_until_cleared", || {
        for workers in 2..=6 {
            let nodes = Arc::new(vec![node(0, &[(1, 0), (2, 0)]), node(1, &[]), node(2, &[])]);
            let gates = Arc::new(
                (0..nodes.len())
                    .map(|_| {
                        let (tx, rx) = mpsc::channel();
                        for _ in 0..3 {
                            tx.send(()).unwrap();
                        }
                        Mutex::new(rx)
                    })
                    .collect::<Vec<_>>(),
            );
            let (tx, _rx) = mpsc::channel();
            let worker_tx = tx.clone();
            let mut resolver = AsyncGraphResolverImpl::new(move || Loader {
                nodes: nodes.clone(),
                gates: gates.clone(),
                events: worker_tx.clone(),
                failures: Arc::default(),
            })
            .with_max_concurrency(workers);
            let first = resolver.priority_control();
            let second = resolver.priority_control();
            let mut handler = Handler {
                events: tx,
                gates: vec![None, None, None],
                local: Rc::default(),
            };
            first.set_priority(2, 10);
            for _ in 0..2 {
                let graph = resolver.graph_resolve(&mut handler, &0).unwrap();
                assert_eq!(graph.node_weights().copied().collect::<Vec<_>>(), [0, 2, 1]);
            }
            second.clear_priority(&2);
            let graph = resolver.graph_resolve(&mut handler, &0).unwrap();
            assert_eq!(graph.node_weights().copied().collect::<Vec<_>>(), [0, 1, 2]);
        }
    });
}

#[test]
fn clearing_override_uses_priority_raised_by_a_later_incoming_edge() {
    isolated(
        "clearing_override_uses_priority_raised_by_a_later_incoming_edge",
        || {
            for workers in 2..=6 {
                let mut run = Run::new(
                    workers,
                    vec![
                        node(0, &[(1, 10), (2, 10), (4, 7)]),
                        node(1, &[(3, 5)]),
                        node(2, &[(3, 9)]),
                        node(3, &[]),
                        node(4, &[]),
                    ],
                    &[2],
                    &[],
                );
                run.control.set_priority(3, -1);
                run.release(0);
                run.release(1);
                run.release(2);
                run.await_event(Event::Applied(2));
                run.control.clear_priority(&3);
                // Applying node 2 raises the already-discovered node 3 from 5 to 9.
                // Clearing its override must expose that new base, ahead of node 4.
                let graph = run.finish(&[0, 1, 2, 3, 4], &[]);
                assert_eq!(graph.edge_count(), 5);
            }
        },
    );
}
