#![cfg(not(target_arch = "wasm32"))]

use std::{
    collections::HashMap,
    panic::{AssertUnwindSafe, catch_unwind},
    rc::Rc,
    sync::{
        Arc, Mutex,
        atomic::{AtomicUsize, Ordering},
        mpsc,
    },
    time::Duration,
};

use fe_resolver::{
    ResolutionHandler, Resolver,
    graph::{
        AsyncGraphResolverImpl, DiGraph, GraphNodeOutcome, GraphResolutionHandler, GraphResolver,
        GraphResolverImpl, UnresolvedNode,
    },
};

type Outcome = GraphNodeOutcome<u8, &'static str, &'static str>;
type Graph = DiGraph<&'static str, &'static str>;
type Hook = Arc<dyn Fn(&str) + Send + Sync>;

#[derive(Default)]
struct Activity {
    active: AtomicUsize,
    peak: AtomicUsize,
    dropped: AtomicUsize,
}

struct TestResolver {
    nodes: Arc<HashMap<&'static str, Outcome>>,
    hook: Hook,
    activity: Arc<Activity>,
}

impl Drop for TestResolver {
    fn drop(&mut self) {
        self.activity.dropped.fetch_add(1, Ordering::SeqCst);
    }
}

impl Resolver for TestResolver {
    type Description = &'static str;
    type Resource = Outcome;
    type Error = &'static str;
    type Diagnostic = String;
    type Event = String;

    fn resolve<H: ResolutionHandler<Self>>(
        &mut self,
        handler: &mut H,
        name: &&'static str,
    ) -> Result<H::Item, Self::Error> {
        let active = self.activity.active.fetch_add(1, Ordering::SeqCst) + 1;
        self.activity.peak.fetch_max(active, Ordering::SeqCst);
        (self.hook)(name);
        self.activity.active.fetch_sub(1, Ordering::SeqCst);
        handler.on_resolution_diagnostic(format!("before:{name}"));
        let Some(outcome) = self.nodes.get(name) else {
            return Err("missing");
        };
        // Deliberately use a different callback description to exercise capture.
        let result = handler.handle_resolution(&outcome.canonical_description, outcome.clone());
        if *name == "multi" {
            handler.handle_resolution(&"unselected", node("unselected", &[]));
        }
        handler.on_resolution_event(format!("after:{name}"));
        handler.on_resolution_error(name, "reported");
        if *name == "late-error" {
            Err("late failure")
        } else {
            Ok(result)
        }
    }
}

#[derive(Default)]
struct Handler {
    trace: Vec<String>,
    // The real driver likewise owns thread-local state.
    thread_local: Rc<()>,
    reject: Option<&'static str>,
    panic_at: Option<&'static str>,
}

impl ResolutionHandler<TestResolver> for Handler {
    type Item = Result<Outcome, &'static str>;
    fn on_resolution_diagnostic(&mut self, diagnostic: String) {
        self.trace.push(diagnostic);
    }
    fn on_resolution_event(&mut self, event: String) {
        self.trace.push(event);
    }
    fn on_resolution_error(&mut self, name: &&'static str, error: &'static str) {
        self.trace.push(format!("error:{name}:{error}"));
    }
    fn handle_resolution(&mut self, name: &&'static str, outcome: Outcome) -> Self::Item {
        assert_ne!(Some(*name), self.panic_at, "handler panic");
        assert_eq!(Rc::strong_count(&self.thread_local), 1);
        self.trace.push(format!("handle:{name}"));
        if self.reject == Some(*name) {
            Err("rejected")
        } else {
            Ok(outcome)
        }
    }
}

impl GraphResolutionHandler<&'static str, Graph> for Handler {
    type Item = Graph;
    fn handle_graph_resolution(&mut self, root: &&'static str, graph: Graph) -> Graph {
        self.trace.push(format!("graph:{root}"));
        graph
    }
}

fn node(name: &'static str, edges: &[(&'static str, u8, &'static str)]) -> Outcome {
    Outcome {
        canonical_description: name,
        aliases: Vec::new(),
        forward_nodes: edges
            .iter()
            .map(|&(description, priority, edge)| UnresolvedNode {
                description,
                priority,
                edge,
            })
            .collect(),
    }
}

fn ordered_graph(
    graph: &Graph,
) -> (
    Vec<&'static str>,
    Vec<(&'static str, &'static str, &'static str)>,
) {
    (
        graph.node_weights().copied().collect(),
        graph
            .edge_indices()
            .map(|edge| {
                let (a, b) = graph.edge_endpoints(edge).unwrap();
                (graph[a], graph[b], graph[edge])
            })
            .collect(),
    )
}

#[test]
fn overlaps_loads_but_preserves_priority_callbacks_and_graph_order() {
    for workers in 2..=6 {
        for controlled in [false, true] {
            check_priority_callbacks_and_graph_order(workers, controlled);
        }
    }
}

fn check_priority_callbacks_and_graph_order(workers: usize, controlled: bool) {
    let nodes = Arc::new(HashMap::from([
        (
            "root",
            node("root", &[("a", 2, "a"), ("b", 2, "b"), ("low", 0, "low")]),
        ),
        ("a", node("a", &[("higher", 3, "higher")])),
        ("b", node("b", &[])),
        ("higher", node("higher", &[])),
        ("low", node("low", &[])),
    ]));
    let mut sync = GraphResolverImpl::new(TestResolver {
        nodes: nodes.clone(),
        hook: Arc::new(|_| {}),
        activity: Arc::default(),
    });
    let mut expected = Handler::default();
    let expected_graph = sync.graph_resolve(&mut expected, &"root").unwrap();
    assert_eq!(
        ordered_graph(&expected_graph).0,
        ["root", "a", "higher", "b", "low"]
    );

    let (a_tx, a_rx) = mpsc::channel();
    let (b_tx, b_rx) = mpsc::channel();
    let a_rx = Mutex::new(a_rx);
    let b_rx = Mutex::new(b_rx);
    let hook: Hook = Arc::new(move |name| match name {
        "a" => {
            a_tx.send(()).unwrap();
            b_rx.lock()
                .unwrap()
                .recv_timeout(Duration::from_secs(5))
                .expect("b must overlap a");
        }
        "b" => {
            a_rx.lock()
                .unwrap()
                .recv_timeout(Duration::from_secs(5))
                .expect("a must overlap b");
            b_tx.send(()).unwrap();
        }
        _ => (),
    });
    let activity = Arc::new(Activity::default());
    let counters = activity.clone();
    let mut resolver = AsyncGraphResolverImpl::new(move || TestResolver {
        nodes: nodes.clone(),
        hook: hook.clone(),
        activity: counters.clone(),
    })
    .with_max_concurrency(workers);
    if controlled {
        resolver.enable_priority_control();
    }
    let mut actual = Handler::default();
    let graph = resolver.graph_resolve(&mut actual, &"root").unwrap();
    assert_eq!(ordered_graph(&graph), ordered_graph(&expected_graph));
    assert_eq!(actual.trace, expected.trace);
    assert_eq!(activity.peak.load(Ordering::SeqCst), 2);
    // Only the two overlapping loads needed workers, even at a larger limit.
    assert_eq!(activity.dropped.load(Ordering::SeqCst), 2);
}

#[test]
fn worker_loads_inherit_the_callers_tracing_context() {
    let _subscriber = test_utils::setup_tracing(tracing::Level::INFO);
    let span = tracing::info_span!("resolve_test_graph");
    let span_id = span.id().expect("subscriber records the test span");
    let _entered = span.enter();
    let caller = std::thread::current().id();
    let mut resolver = AsyncGraphResolverImpl::new(move || {
        let expected = span_id.clone();
        TestResolver {
            nodes: Arc::new(HashMap::from([("root", node("root", &[]))])),
            hook: Arc::new(move |_| {
                assert_ne!(std::thread::current().id(), caller);
                assert_eq!(tracing::Span::current().id().as_ref(), Some(&expected));
            }),
            activity: Arc::default(),
        }
    });
    resolver
        .graph_resolve(&mut Handler::default(), &"root")
        .unwrap();
}

#[test]
fn aliases_cycles_duplicate_edges_and_failures_match_sync() {
    let mut aliased = node("canonical", &[("root", 1, "cycle")]);
    aliased.aliases.push("redundant");
    let nodes = Arc::new(HashMap::from([
        (
            "root",
            node(
                "root",
                &[
                    ("alias", 1, "first"),
                    ("redundant", 1, "second"),
                    ("alias", 1, "duplicate"),
                    ("bad", 1, "bad"),
                    ("missing", 1, "missing"),
                ],
            ),
        ),
        ("alias", aliased),
        ("bad", node("bad", &[])),
        // Prefetching redundant returns an error; canonicalization must discard it.
    ]));
    let mut sync = GraphResolverImpl::new(TestResolver {
        nodes: nodes.clone(),
        hook: Arc::new(|_| {}),
        activity: Arc::default(),
    });
    let mut expected = Handler {
        reject: Some("bad"),
        ..Handler::default()
    };
    let expected_graph = sync.graph_resolve(&mut expected, &"root").unwrap();
    for controlled in [false, true] {
        for limit in 0..=6 {
            let nodes = nodes.clone();
            let mut resolver = AsyncGraphResolverImpl::new(move || TestResolver {
                nodes: nodes.clone(),
                hook: Arc::new(|_| {}),
                activity: Arc::default(),
            })
            .with_max_concurrency(limit);
            if controlled {
                resolver.enable_priority_control();
            }
            let mut actual = Handler {
                reject: Some("bad"),
                ..Handler::default()
            };
            let graph = resolver.graph_resolve(&mut actual, &"root").unwrap();
            assert_eq!(ordered_graph(&graph), ordered_graph(&expected_graph));
            assert_eq!(actual.trace, expected.trace);
        }
    }
}

#[test]
fn redundant_alias_load_does_not_block_child_discovery_without_priority_updates() {
    for workers in 2..=6 {
        for controlled in [false, true] {
            let mut alias = node("canonical", &[("child", 1, "child")]);
            alias.aliases.push("redundant");
            let nodes = Arc::new(HashMap::from([
                (
                    "root",
                    node("root", &[("alias", 1, "first"), ("redundant", 1, "second")]),
                ),
                ("alias", alias),
                ("child", node("child", &[])),
                // The speculative failure for this alias must also be discarded.
            ]));
            let mut sync = GraphResolverImpl::new(TestResolver {
                nodes: nodes.clone(),
                hook: Arc::new(|_| {}),
                activity: Arc::default(),
            });
            let mut expected = Handler::default();
            let expected_graph = sync.graph_resolve(&mut expected, &"root").unwrap();

            let (started_tx, started_rx) = mpsc::channel();
            let (child_tx, child_rx) = mpsc::channel();
            let started_rx = Mutex::new(started_rx);
            let child_rx = Mutex::new(child_rx);
            let hook: Hook = Arc::new(move |name| match name {
                "alias" => started_rx
                    .lock()
                    .unwrap()
                    .recv_timeout(Duration::from_secs(5))
                    .unwrap(),
                "redundant" => {
                    started_tx.send(()).unwrap();
                    // The child can only be loaded after applying the canonical
                    // result and skipping the earlier, still-running alias.
                    child_rx
                        .lock()
                        .unwrap()
                        .recv_timeout(Duration::from_secs(5))
                        .expect("redundant alias must not block child discovery");
                }
                "child" => child_tx.send(()).unwrap(),
                _ => (),
            });
            let mut resolver = AsyncGraphResolverImpl::new(move || TestResolver {
                nodes: nodes.clone(),
                hook: hook.clone(),
                activity: Arc::default(),
            })
            .with_max_concurrency(workers);
            if controlled {
                // Obtaining an unused handle must not select a different scheduler.
                resolver.enable_priority_control();
            }
            let mut actual = Handler::default();
            let graph = resolver.graph_resolve(&mut actual, &"root").unwrap();
            assert_eq!(ordered_graph(&graph), ordered_graph(&expected_graph));
            assert_eq!(actual.trace, expected.trace);
        }
    }
}

#[test]
fn missing_root_reports_failure_without_final_graph_callback() {
    let mut resolver = AsyncGraphResolverImpl::new(|| TestResolver {
        nodes: Arc::default(),
        hook: Arc::new(|_| {}),
        activity: Arc::default(),
    });
    let mut handler = Handler::default();
    assert!(resolver.graph_resolve(&mut handler, &"root").is_err());
    assert_eq!(handler.trace, ["before:root", "error:root:missing"]);
}

#[cfg(target_os = "linux")]
#[test]
fn thread_quota_preserves_graph_with_zero_or_one_worker() {
    const MODE: &str = "FE_GRAPH_THREAD_QUOTA_TEST";
    let Ok(mode) = std::env::var(MODE) else {
        for mode in ["zero", "one"] {
            run_isolated(
                "thread_quota_preserves_graph_with_zero_or_one_worker",
                MODE,
                mode,
            );
        }
        return;
    };

    // Only the isolated child inherits this quota across all of its threads.
    fn deny_new_threads() {
        let quota = libc::rlimit {
            rlim_cur: 0,
            rlim_max: 0,
        };
        assert_eq!(unsafe { libc::setrlimit(libc::RLIMIT_NPROC, &quota) }, 0);
    }
    let inline = mode == "zero";
    if inline {
        deny_new_threads();
    }
    let caller = std::thread::current().id();
    let loads = Arc::new(Mutex::new(Vec::new()));
    let observed = loads.clone();
    let activity = Arc::new(Activity::default());
    let counters = activity.clone();
    let mut resolver = AsyncGraphResolverImpl::new(move || {
        let observed = observed.clone();
        TestResolver {
            nodes: Arc::new(HashMap::from([
                ("root", node("root", &[("left", 1, "l"), ("right", 1, "r")])),
                ("left", node("left", &[])),
                ("right", node("right", &[])),
            ])),
            hook: Arc::new(move |name| {
                if !inline && name == "root" {
                    deny_new_threads();
                }
                observed.lock().unwrap().push(std::thread::current().id());
            }),
            activity: counters.clone(),
        }
    })
    .with_max_concurrency(4);
    let graph = resolver
        .graph_resolve(&mut Handler::default(), &"root")
        .unwrap();
    assert_eq!(ordered_graph(&graph).0, ["root", "left", "right"]);
    // Privileged Linux processes can bypass RLIMIT_NPROC.
    if let Ok(thread) = std::thread::Builder::new().spawn(|| ()) {
        thread.join().unwrap();
        return;
    }
    let loads = loads.lock().unwrap();
    assert_eq!(loads.len(), 3);
    assert!(loads.iter().all(|id| *id == loads[0]));
    assert_eq!(loads[0] == caller, inline);
    assert_eq!(activity.dropped.load(Ordering::SeqCst), 1);
}

// Run panic paths in subprocesses so a regression cannot hang the test runner.
#[test]
fn panics_propagate_and_workers_are_joined() {
    const MODE: &str = "FE_GRAPH_PANIC_TEST";
    if let Ok(mode) = std::env::var(MODE) {
        let activity = Arc::new(Activity::default());
        let counters = activity.clone();
        let controlled = mode.ends_with("-controlled");
        let mode = mode.strip_suffix("-controlled").unwrap_or(&mode);
        let factory_panics = mode == "factory";
        let worker_panics = mode == "worker";
        let mut resolver = AsyncGraphResolverImpl::new(move || {
            assert!(!factory_panics, "factory panic");
            TestResolver {
                nodes: Arc::new(HashMap::from([
                    ("root", node("root", &[("left", 1, "l"), ("right", 1, "r")])),
                    ("left", node("left", &[])),
                    ("right", node("right", &[])),
                ])),
                hook: Arc::new(move |name| {
                    assert!(!(worker_panics && name == "left"), "worker panic")
                }),
                activity: counters.clone(),
            }
        })
        .with_max_concurrency(2);
        let control = controlled.then(|| resolver.enable_priority_control());
        let mut handler = Handler {
            panic_at: if mode == "handler" {
                Some("left")
            } else {
                None
            },
            ..Handler::default()
        };
        let panic = catch_unwind(AssertUnwindSafe(|| {
            resolver.graph_resolve(&mut handler, &"root")
        }));
        assert!(panic.is_err());
        if !factory_panics {
            assert_eq!(activity.dropped.load(Ordering::SeqCst), 2);
        }
        if mode == "handler" {
            // The same resolver and an existing handle must remain usable after
            // unwinding; a fresh call installs a fresh scheduler notification.
            if let Some(control) = &control {
                control.set_priority("root", 10);
            }
            handler.panic_at = None;
            let graph = resolver.graph_resolve(&mut handler, &"root").unwrap();
            assert_eq!(graph.node_count(), 3);
            assert_eq!(activity.dropped.load(Ordering::SeqCst), 4);
            if let Some(control) = &control {
                control.clear_priority(&"root");
            }
        }
        return;
    }
    for mode in [
        "factory",
        "worker",
        "handler",
        "factory-controlled",
        "worker-controlled",
        "handler-controlled",
    ] {
        run_isolated("panics_propagate_and_workers_are_joined", MODE, mode);
    }
}

fn run_isolated(test: &str, variable: &str, mode: &str) {
    let mut child = std::process::Command::new(std::env::current_exe().unwrap())
        .args(["--exact", test, "--nocapture"])
        .env(variable, mode)
        .spawn()
        .unwrap();
    let deadline = std::time::Instant::now() + Duration::from_secs(10);
    loop {
        if let Some(status) = child.try_wait().unwrap() {
            assert!(status.success(), "{test} ({mode}) failed");
            return;
        }
        if std::time::Instant::now() >= deadline {
            child.kill().unwrap();
            child.wait().unwrap();
            panic!("{test} ({mode}) timed out");
        }
        std::thread::sleep(Duration::from_millis(10));
    }
}

#[test]
fn replays_multiple_resources_and_callbacks_before_a_late_error() {
    let nodes = Arc::new(HashMap::from([
        (
            "root",
            node("root", &[("multi", 0, "multi"), ("late-error", 0, "error")]),
        ),
        ("multi", node("multi", &[])),
        ("late-error", node("late-error", &[])),
    ]));
    let mut sync = GraphResolverImpl::new(TestResolver {
        nodes: nodes.clone(),
        hook: Arc::new(|_| {}),
        activity: Arc::default(),
    });
    let mut expected = Handler::default();
    let expected_graph = sync.graph_resolve(&mut expected, &"root").unwrap();
    let mut resolver = AsyncGraphResolverImpl::new(move || TestResolver {
        nodes: nodes.clone(),
        hook: Arc::new(|_| {}),
        activity: Arc::default(),
    });
    let mut actual = Handler::default();
    let graph = resolver.graph_resolve(&mut actual, &"root").unwrap();
    assert_eq!(ordered_graph(&graph).0, ["root", "multi"]);
    assert_eq!(ordered_graph(&graph), ordered_graph(&expected_graph));
    assert_eq!(actual.trace, expected.trace);
}
