//! Check node timelines against small, explicitly specified graph schedules.
//!
//! Run wall-clock checks with:
//! `cargo test -p fe-resolver --test graph_schedule -- --ignored --nocapture`
//! The uneven-branch case describes the current ordered-callback contract; its
//! 400 ms budget does not establish that the 300 ms eager schedule is impossible.
#![cfg(not(target_arch = "wasm32"))]
#![allow(clippy::print_stdout)]

use std::{
    convert::Infallible,
    sync::{Arc, Mutex, mpsc},
    thread,
    time::{Duration, Instant},
};

use fe_resolver::{
    ResolutionHandler, Resolver,
    graph::{
        AsyncGraphResolverImpl, DiGraph, GraphResolutionHandler, GraphResolver, UnresolvedNode,
    },
};

type Graph = DiGraph<usize, ()>;
type Gate = Mutex<mpsc::Receiver<()>>;
const WATCHDOG: Duration = Duration::from_secs(5);

#[derive(Clone)]
struct Node {
    load_ms: u64,
    handler_ms: u64,
    children: Vec<usize>,
}

fn node(load_ms: u64, children: &[usize]) -> Node {
    Node {
        load_ms,
        handler_ms: 0,
        children: children.to_vec(),
    }
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
enum Stage {
    Started,
    Ready,
    Handling,
    Applied,
}

#[derive(Clone, Copy, Debug)]
struct Event {
    node: usize,
    stage: Stage,
    at: Duration,
}

struct Probe {
    epoch: Instant,
    events: Mutex<Vec<Event>>,
    notify: mpsc::Sender<Event>,
}

impl Probe {
    fn record(&self, node: usize, stage: Stage) {
        let mut events = self.events.lock().unwrap();
        let event = Event {
            node,
            stage,
            at: self.epoch.elapsed(),
        };
        events.push(event);
        let _ = self.notify.send(event);
    }
}

struct InstrumentedResolver {
    nodes: Arc<Vec<Node>>,
    gates: Option<Arc<Vec<Gate>>>,
    probe: Arc<Probe>,
}

impl Resolver for InstrumentedResolver {
    type Description = usize;
    type Resource = Node;
    type Error = Infallible;
    type Diagnostic = ();
    type Event = ();

    fn resolve<H: ResolutionHandler<Self>>(
        &mut self,
        handler: &mut H,
        id: &usize,
    ) -> Result<H::Item, Infallible> {
        self.probe.record(*id, Stage::Started);
        if let Some(gates) = &self.gates {
            gates[*id]
                .lock()
                .unwrap()
                .recv_timeout(WATCHDOG)
                .expect("node gate timed out");
        }
        let node = self.nodes[*id].clone();
        if node.load_ms != 0 {
            thread::sleep(Duration::from_millis(node.load_ms));
        }
        // Record on the worker itself: resolver callbacks are replayed later,
        // so timing only the handler would hide completion-to-handler delays.
        self.probe.record(*id, Stage::Ready);
        Ok(handler.handle_resolution(id, node))
    }
}

struct TimingHandler(Arc<Probe>);

impl ResolutionHandler<InstrumentedResolver> for TimingHandler {
    type Item = Vec<UnresolvedNode<(), usize, ()>>;

    fn handle_resolution(&mut self, id: &usize, node: Node) -> Self::Item {
        self.0.record(*id, Stage::Handling);
        if node.handler_ms != 0 {
            thread::sleep(Duration::from_millis(node.handler_ms));
        }
        let children = node
            .children
            .into_iter()
            .map(|description| UnresolvedNode {
                priority: (),
                description,
                edge: (),
            })
            .collect();
        self.0.record(*id, Stage::Applied);
        children
    }
}

impl GraphResolutionHandler<usize, Graph> for TimingHandler {
    type Item = Graph;
    fn handle_graph_resolution(&mut self, _: &usize, graph: Graph) -> Graph {
        graph
    }
}

fn resolve(
    nodes: Arc<Vec<Node>>,
    workers: usize,
    gates: Option<Arc<Vec<Gate>>>,
    probe: Arc<Probe>,
) -> Graph {
    let worker_probe = probe.clone();
    AsyncGraphResolverImpl::new(move || InstrumentedResolver {
        nodes: nodes.clone(),
        gates: gates.clone(),
        probe: worker_probe.clone(),
    })
    .with_max_concurrency(workers)
    .graph_resolve(&mut TimingHandler(probe), &0)
    .unwrap()
}

fn probe() -> (Arc<Probe>, mpsc::Receiver<Event>) {
    let (notify, receiver) = mpsc::channel();
    (
        Arc::new(Probe {
            epoch: Instant::now(),
            events: Mutex::new(Vec::new()),
            notify,
        }),
        receiver,
    )
}

fn time(events: &[Event], node: usize, stage: Stage) -> Duration {
    let matches: Vec<_> = events
        .iter()
        .filter(|event| event.node == node && event.stage == stage)
        .collect();
    assert_eq!(
        matches.len(),
        1,
        "node {node} {stage:?} must happen exactly once: {events:?}"
    );
    matches[0].at
}

fn check(nodes: &[Node], graph: &Graph, events: &[Event], workers: usize) {
    assert_eq!(graph.node_count(), nodes.len());
    let mut actual: Vec<_> = graph
        .edge_indices()
        .map(|edge| {
            let (a, b) = graph.edge_endpoints(edge).unwrap();
            (graph[a], graph[b])
        })
        .collect();
    let mut expected: Vec<_> = nodes
        .iter()
        .enumerate()
        .flat_map(|(a, node)| node.children.iter().map(move |&b| (a, b)))
        .collect();
    actual.sort();
    expected.sort();
    assert_eq!(actual, expected);
    assert_eq!(events.len(), nodes.len() * 4);
    let mut active = 0;
    let mut handling = false;
    for event in events {
        match event.stage {
            Stage::Started => {
                active += 1;
                assert!(active <= workers, "worker limit exceeded");
            }
            Stage::Ready => {
                assert!(active > 0);
                active -= 1;
            }
            Stage::Handling => {
                assert!(!handling, "handlers must be serial");
                handling = true;
            }
            Stage::Applied => {
                assert!(handling);
                handling = false;
            }
        }
    }
    assert_eq!(active, 0);
    assert!(!handling);
    for (id, node) in nodes.iter().enumerate() {
        let start = time(events, id, Stage::Started);
        let ready = time(events, id, Stage::Ready);
        let handling = time(events, id, Stage::Handling);
        let applied = time(events, id, Stage::Applied);
        assert!(ready >= start + Duration::from_millis(node.load_ms));
        assert!(handling >= ready);
        assert!(applied >= handling + Duration::from_millis(node.handler_ms));
        if id != 0 {
            // These are discovery edges, not DAG execution prerequisites: a
            // shared dependency becomes available from its FIRST applied parent.
            let discovered = nodes
                .iter()
                .enumerate()
                .filter(|(_, n)| n.children.contains(&id))
                .map(|(parent, _)| time(events, parent, Stage::Applied))
                .min()
                .unwrap();
            assert!(start >= discovered, "node {id} started before discovery");
        }
    }
}

fn await_event(rx: &mpsc::Receiver<Event>, node: usize, stage: Stage) {
    loop {
        let event = rx
            .recv_timeout(WATCHDOG)
            .expect("scheduler made no progress");
        if event.node == node && event.stage == stage {
            return;
        }
    }
}

// Controlled gates impose completion order without asserting wall-clock speed.
#[test]
fn fast_node_finishes_before_its_ordered_handler_and_child_discovery() {
    for workers in 2..=6 {
        check_ordered_discovery(workers);
    }
}

fn check_ordered_discovery(workers: usize) {
    let nodes = Arc::new(vec![
        node(0, &[1, 2]),
        node(0, &[]),
        node(0, &[3]),
        node(0, &[]),
    ]);
    let (probe, rx) = probe();
    let (releases, gates): (Vec<_>, Vec<_>) = (0..nodes.len())
        .map(|_| {
            let (tx, rx) = mpsc::channel();
            (tx, Mutex::new(rx))
        })
        .unzip();
    let graph_nodes = nodes.clone();
    let graph_probe = probe.clone();
    let graph_thread =
        thread::spawn(move || resolve(graph_nodes, workers, Some(Arc::new(gates)), graph_probe));
    releases[0].send(()).unwrap();
    // Both independent loads must start while neither is permitted to finish.
    let mut started = [false; 2];
    while !started.iter().all(|started| *started) {
        let event = rx
            .recv_timeout(WATCHDOG)
            .expect("independent loads did not overlap");
        if event.stage == Stage::Started && (1..=2).contains(&event.node) {
            started[event.node - 1] = true;
        }
    }
    releases[2].send(()).unwrap();
    await_event(&rx, 2, Stage::Ready);
    releases[1].send(()).unwrap();
    await_event(&rx, 3, Stage::Started);
    releases[3].send(()).unwrap();
    let graph = graph_thread.join().unwrap();
    let events = probe.events.lock().unwrap();
    check(&nodes, &graph, &events, workers);
    assert!(time(&events, 2, Stage::Ready) < time(&events, 1, Stage::Ready));
    assert!(time(&events, 2, Stage::Handling) >= time(&events, 1, Stage::Applied));
    assert!(time(&events, 3, Stage::Started) >= time(&events, 2, Stage::Applied));
}

// Every configured worker must be usable, and a wider frontier must drain
// without exceeding that limit. Gates make this independent of machine speed.
#[test]
fn wide_frontier_uses_every_worker() {
    for workers in 2..=6 {
        let width = workers + 2;
        let mut nodes = vec![node(0, &(1..=width).collect::<Vec<_>>())];
        nodes.extend((0..width).map(|_| node(0, &[])));
        let nodes = Arc::new(nodes);
        let (probe, rx) = probe();
        let (releases, gates): (Vec<_>, Vec<_>) = (0..nodes.len())
            .map(|_| {
                let (tx, rx) = mpsc::channel();
                (tx, Mutex::new(rx))
            })
            .unzip();
        let graph_nodes = nodes.clone();
        let graph_probe = probe.clone();
        let graph_thread = thread::spawn(move || {
            resolve(graph_nodes, workers, Some(Arc::new(gates)), graph_probe)
        });
        releases[0].send(()).unwrap();
        let mut started = vec![false; workers];
        while !started.iter().all(|&value| value) {
            let event = rx.recv_timeout(WATCHDOG).expect("pool did not fill");
            if event.node != 0 {
                assert_eq!(event.stage, Stage::Started);
                assert!(event.node <= workers, "loaded beyond the initial window");
                started[event.node - 1] = true;
            }
        }
        for release in &releases[1..] {
            release.send(()).unwrap();
        }
        let graph = graph_thread.join().unwrap();
        let events = probe.events.lock().unwrap();
        check(&nodes, &graph, &events, workers);
        let latest_start = (1..=workers)
            .map(|id| time(&events, id, Stage::Started))
            .max()
            .unwrap();
        let earliest_ready = (1..=workers)
            .map(|id| time(&events, id, Stage::Ready))
            .min()
            .unwrap();
        assert!(latest_start < earliest_ready);
    }
}

struct Case {
    name: &'static str,
    workers: usize,
    nodes: Vec<Node>,
    // Hand-calculated millisecond schedule: start, ready, handling, applied per node.
    expected: Vec<[u64; 4]>,
    total_ms: u64,
}

fn cases(workers: usize) -> Vec<Case> {
    let mut fanout = vec![node(0, &(1..=8).collect::<Vec<_>>())];
    fanout.extend((0..8).map(|_| node(100, &[])));
    let mut fanout_times = vec![[0; 4]];
    fanout_times.extend((0..8).map(|i| {
        let start = (i / workers as u64) * 100;
        [start, start + 100, start + 100, start + 100]
    }));
    let mut costly_handler = node(100, &[]);
    costly_handler.handler_ms = 100;
    vec![
        Case {
            name: "eight independent nodes",
            workers,
            nodes: fanout,
            expected: fanout_times,
            total_ms: 8_u64.div_ceil(workers as u64) * 100,
        },
        Case {
            name: "four-node chain",
            workers,
            nodes: vec![
                node(0, &[1]),
                node(100, &[2]),
                node(100, &[3]),
                node(100, &[4]),
                node(100, &[]),
            ],
            expected: vec![
                [0; 4],
                [0, 100, 100, 100],
                [100, 200, 200, 200],
                [200, 300, 300, 300],
                [300, 400, 400, 400],
            ],
            total_ms: 400,
        },
        Case {
            name: "two branches / two levels",
            workers,
            nodes: vec![
                node(0, &[1, 2]),
                node(100, &[3]),
                node(100, &[4]),
                node(100, &[]),
                node(100, &[]),
            ],
            expected: vec![
                [0; 4],
                [0, 100, 100, 100],
                [0, 100, 100, 100],
                [100, 200, 200, 200],
                [100, 200, 200, 200],
            ],
            total_ms: 200,
        },
        Case {
            name: "diamond / shared dependency loaded once",
            workers,
            nodes: vec![
                node(0, &[1, 2]),
                node(100, &[3]),
                node(100, &[3]),
                node(100, &[]),
            ],
            expected: vec![
                [0; 4],
                [0, 100, 100, 100],
                [0, 100, 100, 100],
                [100, 200, 200, 200],
            ],
            total_ms: 200,
        },
        Case {
            name: "100ms handler work after concurrent loads",
            workers,
            nodes: vec![node(0, &[1, 2]), costly_handler, node(100, &[])],
            expected: vec![[0; 4], [0, 100, 100, 200], [0, 100, 200, 200]],
            total_ms: 200,
        },
        Case {
            name: "uneven branches / ordered callbacks (eager-discovery lower bound: 300ms)",
            workers,
            nodes: vec![
                node(0, &[1, 2]),
                node(300, &[]),
                node(100, &[3]),
                node(100, &[]),
            ],
            expected: vec![
                [0; 4],
                [0, 300, 300, 300],
                [0, 100, 300, 300],
                [300, 400, 400, 400],
            ],
            total_ms: 400,
        },
    ]
}

#[test]
#[ignore = "manual per-node and total timing assertions; run with --ignored --nocapture"]
fn node_and_total_times_match_declared_schedules() {
    // Absolute upper slack for OS scheduling/startup. Logical ordering and minimum
    // durations above are strict. Keep wall-clock budgets out of default CI.
    const SLACK: Duration = Duration::from_millis(40);
    for case in (2..=6).flat_map(cases) {
        let (probe, _rx) = probe();
        let nodes = Arc::new(case.nodes);
        let graph = resolve(nodes.clone(), case.workers, None, probe.clone());
        let total = probe.epoch.elapsed();
        let events = probe.events.lock().unwrap();
        println!(
            "\n{} / {} workers: expected {} ms, observed {:.2} ms (upper slack {} ms)",
            case.name,
            case.workers,
            case.total_ms,
            total.as_secs_f64() * 1000.0,
            SLACK.as_millis()
        );
        println!(
            "node   expected start/ready/handling/applied (ms)   observed start/ready/handling/applied (ms)"
        );
        for (id, expected) in case.expected.iter().enumerate() {
            let observed = [
                Stage::Started,
                Stage::Ready,
                Stage::Handling,
                Stage::Applied,
            ]
            .map(|stage| time(&events, id, stage).as_secs_f64() * 1000.0);
            println!("{id:>4}   {expected:>7?}   {observed:.2?}");
        }
        check(&nodes, &graph, &events, case.workers);
        for (id, expected) in case.expected.iter().enumerate() {
            for (stage, expected_ms) in [
                Stage::Started,
                Stage::Ready,
                Stage::Handling,
                Stage::Applied,
            ]
            .into_iter()
            .zip(expected)
            {
                let actual = time(&events, id, stage);
                let expected = Duration::from_millis(*expected_ms);
                assert!(
                    actual >= expected && actual <= expected + SLACK,
                    "{} node {id} {stage:?}: expected {expected:?} + up to {SLACK:?}, observed {actual:?}",
                    case.name
                );
            }
        }
        let expected = Duration::from_millis(case.total_ms);
        assert!(
            total >= expected && total <= expected + SLACK,
            "{} total {total:?} outside expected budget",
            case.name
        );
    }
}
