//! Concurrent resource loading with serial, priority-ordered graph construction.

use std::{
    collections::{HashMap, HashSet},
    marker::PhantomData,
    panic::{AssertUnwindSafe, catch_unwind, resume_unwind},
    sync::{Arc, Condvar, Mutex, mpsc},
    thread::{self, JoinHandle},
};

use indexmap::IndexMap;

use super::{
    DEFAULT_MAX_CONCURRENCY, DiGraph, GraphNodeResolution, GraphResolutionHandler, GraphResolver,
    NodeIndex, UnresolvableRootNode,
    loading::LoadedNode,
    shared::{GraphState, UnresolvedMap, canonicalize_description},
};
use crate::Resolver;

/// Changes priorities for one concurrent graph resolver without borrowing its handler.
///
/// Obtain this cloneable handle through [`AsyncGraphResolverImpl::priority_control`].
/// Overrides replace (rather than add to) the priority supplied by incoming edges.
/// They apply at the next scheduling decision, including while waiting for a load.
/// Already dispatched loads and callbacks already being replayed are not interrupted.
/// Equal priorities retain discovery order.
///
/// Overrides use exact node descriptions, are not inherited by children or forwarded
/// through aliases, and persist across calls on the same resolver until cleared.
/// An unknown description is remembered for later discovery; it does not create a
/// node. Changing an already applied node does not load or apply it again.
pub struct PriorityControl<D, P> {
    shared: Arc<Mutex<PriorityState<D, P>>>,
}

// A notification belongs to this resolution call, not to the caller's shared
// thread::park token. Generic Clone/Hash/Ord implementations can use that token.
#[derive(Default)]
struct Wake {
    pending: Mutex<bool>,
    ready: Condvar,
}

impl Wake {
    fn notify(&self) {
        *self.pending.lock().expect("scheduler wake lock") = true;
        self.ready.notify_one();
    }

    fn reset(&self) {
        *self.pending.lock().expect("scheduler wake lock") = false;
    }

    fn wait(&self) {
        let mut pending = self.pending.lock().expect("scheduler wake lock");
        while !*pending {
            pending = self.ready.wait(pending).expect("scheduler wake lock");
        }
    }
}

struct PriorityState<D, P> {
    overrides: HashMap<D, P>,
    waiter: Option<Arc<Wake>>,
}

impl<D, P> Clone for PriorityControl<D, P> {
    fn clone(&self) -> Self {
        Self {
            shared: self.shared.clone(),
        }
    }
}

impl<D: Eq + std::hash::Hash, P> PriorityControl<D, P> {
    /// Sets an explicit priority, waking an active resolution call to reconsider work.
    pub fn set_priority(&self, description: D, priority: P) {
        let mut state = self.shared.lock().expect("priority control lock");
        state.overrides.insert(description, priority);
        if let Some(waiter) = &state.waiter {
            waiter.notify();
        }
    }

    /// Restores the node's incoming-edge priority, waking an active resolution call.
    pub fn clear_priority(&self, description: &D) {
        let mut state = self.shared.lock().expect("priority control lock");
        state.overrides.remove(description);
        if let Some(waiter) = &state.waiter {
            waiter.notify();
        }
    }
}

// Unregister even when a resolver or handler panics. Handles may outlive a call.
struct PriorityListener<D, P>(PriorityControl<D, P>);

impl<D, P> Drop for PriorityListener<D, P> {
    fn drop(&mut self) {
        // A user-defined priority/description operation may have panicked while
        // holding the lock. Unregister without a second panic during unwinding.
        self.0
            .shared
            .lock()
            .unwrap_or_else(|err| err.into_inner())
            .waiter = None;
    }
}

/// Loads independent nodes on worker threads while keeping graph construction and
/// all `ResolutionHandler` callbacks on the calling thread. The call itself blocks.
///
/// Workers are started on demand up to the configured limit. If the OS refuses
/// another thread, the pool continues at its available capacity. If it cannot
/// start even one worker, resource loads run serially on the caller.
///
/// Each worker owns a resolver supplied by the factory. Resolvers must be independent:
/// their results must not depend on which worker handles a node or on earlier handler
/// callbacks. Shared external resources (such as a checkout cache) must be synchronized
/// by the resolver. Handlers need not implement `Send`.
///
/// Nodes of the current highest priority may be prefetched. Results are applied in
/// the same priority and insertion order as `GraphResolverImpl`, regardless of worker
/// completion order. A prefetched node made redundant by an alias is discarded without
/// invoking its handler. Its resource-loading side effects may already have occurred.
/// Worker panics propagate to the caller, and all workers are joined on exit.
/// Priority updates can change callback and graph insertion order. Without updates,
/// the same scheduler follows the incoming-edge priorities and stable discovery order.
pub struct AsyncGraphResolverImpl<NR: Resolver, H, E, P> {
    make_resolver: Arc<dyn Fn() -> NR + Send + Sync>,
    max_concurrency: usize,
    priority_control: PriorityControl<NR::Description, P>,
    _types: PhantomData<(H, E, P)>,
}

impl<NR: Resolver, H, E, P> AsyncGraphResolverImpl<NR, H, E, P> {
    /// Creates a resolver with at most four concurrent resource loads.
    pub fn new(make_resolver: impl Fn() -> NR + Send + Sync + 'static) -> Self {
        Self {
            make_resolver: Arc::new(make_resolver),
            max_concurrency: DEFAULT_MAX_CONCURRENCY,
            priority_control: PriorityControl {
                shared: Arc::new(Mutex::new(PriorityState {
                    overrides: HashMap::new(),
                    waiter: None,
                })),
            },
            _types: PhantomData,
        }
    }

    /// Sets the upper bound on worker threads. Zero is treated as one.
    pub fn with_max_concurrency(mut self, max_concurrency: usize) -> Self {
        self.max_concurrency = max_concurrency.max(1);
        self
    }

    /// Returns a live-priority handle usable by another thread
    /// (when the description and priority types are `Send`). Repeated calls return
    /// handles to the same control state; obtaining a handle does not switch modes.
    /// Callbacks still run serially on the caller.
    ///
    /// Callers must tolerate the resulting change in callback order. This is not
    /// enabled by the compiler driver; handlers that depend on metadata established
    /// by earlier callbacks need their own prerequisite/order policy.
    pub fn priority_control(&self) -> PriorityControl<NR::Description, P> {
        self.priority_control.clone()
    }

    /// Compatibility alias for [`Self::priority_control`]. No mode switch is needed.
    pub fn enable_priority_control(&mut self) -> PriorityControl<NR::Description, P> {
        self.priority_control()
    }
}

/// Closing the task channel before joining also handles caller/worker unwinding.
struct WorkerPool<NR: Resolver> {
    tasks: Option<mpsc::Sender<NR::Description>>,
    task_rx: Arc<Mutex<mpsc::Receiver<NR::Description>>>,
    result_tx: mpsc::Sender<thread::Result<LoadedNode<NR>>>,
    results: mpsc::Receiver<thread::Result<LoadedNode<NR>>>,
    make_resolver: Arc<dyn Fn() -> NR + Send + Sync>,
    wake: Arc<Wake>,
    limit: usize,
    inline: Option<NR>,
    workers: Vec<JoinHandle<()>>,
}

impl<NR: Resolver> Drop for WorkerPool<NR> {
    fn drop(&mut self) {
        self.tasks.take();
        let mut failure = None;
        for worker in self.workers.drain(..) {
            if let Err(panic) = worker.join() {
                failure = Some(panic);
            }
        }
        for result in self.results.try_iter() {
            if let Err(panic) = result {
                failure = Some(panic);
            }
        }
        if !thread::panicking()
            && let Some(panic) = failure
        {
            resume_unwind(panic);
        }
    }
}

impl<NR> WorkerPool<NR>
where
    NR: Resolver + Send + 'static,
    NR::Description: Clone + Send + 'static,
    NR::Resource: Send + 'static,
    NR::Error: Send + 'static,
    NR::Diagnostic: Send + 'static,
    NR::Event: Send + 'static,
{
    fn new(
        make_resolver: Arc<dyn Fn() -> NR + Send + Sync>,
        count: usize,
        wake: Arc<Wake>,
    ) -> Self {
        let (task_tx, task_rx) = mpsc::channel();
        let task_rx = Arc::new(Mutex::new(task_rx));
        let (result_tx, results) = mpsc::channel();
        Self {
            tasks: Some(task_tx),
            task_rx,
            result_tx,
            results,
            workers: Vec::new(),
            make_resolver,
            wake,
            limit: count,
            inline: None,
        }
    }

    fn spawn_worker(&mut self) -> std::io::Result<()> {
        let tasks = self.task_rx.clone();
        let results = self.result_tx.clone();
        let make_resolver = self.make_resolver.clone();
        let wake = self.wake.clone();
        let dispatch = tracing::dispatcher::get_default(Clone::clone);
        let span = tracing::Span::current();
        let worker = thread::Builder::new().spawn(move || {
            let outcome = catch_unwind(AssertUnwindSafe(|| {
                let _subscriber = tracing::dispatcher::set_default(&dispatch);
                let _span = span.enter();
                let mut resolver = make_resolver();
                loop {
                    // Release the receiver lock before doing any resolver work.
                    let task = tasks.lock().expect("task receiver lock").recv();
                    let Ok(description) = task else { break };
                    let result = LoadedNode::load(&mut resolver, description);
                    if results.send(Ok(result)).is_err() {
                        break;
                    }
                    wake.notify();
                }
            }));
            if let Err(panic) = outcome {
                let _ = results.send(Err(panic));
                wake.notify();
            }
        })?;
        self.workers.push(worker);
        Ok(())
    }

    /// Reserve capacity before dispatch so work can still be reprioritized
    /// when the OS grants fewer threads than the configured upper bound.
    fn submit(&mut self, description: &NR::Description, demand: usize) -> bool {
        if demand > self.limit {
            return false;
        }
        if self.inline.is_none()
            && demand > self.workers.len()
            && let Err(error) = self.spawn_worker()
        {
            tracing::warn!(target: "resolver", %error, "Could not start another resolver worker");
            self.limit = self.workers.len().max(1);
            if !self.workers.is_empty() {
                return false;
            }
            self.inline = Some((self.make_resolver)());
        }
        if let Some(resolver) = self.inline.as_mut() {
            let result = LoadedNode::load(resolver, description.clone());
            self.result_tx
                .send(Ok(result))
                .unwrap_or_else(|_| unreachable!());
            self.wake.notify();
        } else {
            self.tasks
                .as_ref()
                .expect("open worker pool")
                .send(description.clone())
                .expect("open task receiver");
        }
        true
    }

    fn try_receive(&self) -> Option<LoadedNode<NR>> {
        match self.results.try_recv() {
            Ok(Ok(result)) => Some(result),
            Ok(Err(panic)) => resume_unwind(panic),
            Err(mpsc::TryRecvError::Empty) => None,
            Err(mpsc::TryRecvError::Disconnected) => panic!("all graph resolution workers stopped"),
        }
    }
}

/// Bounded lookahead. The graph's unresolved map remains the source of truth for
/// priority, deduplication, and incoming edges, including nodes being prefetched.
struct Prefetch<NR: Resolver> {
    pool: WorkerPool<NR>,
    pending: HashSet<NR::Description>,
    completed: HashMap<NR::Description, LoadedNode<NR>>,
    discarded: HashSet<NR::Description>,
}

impl<NR> Prefetch<NR>
where
    NR: Resolver + Send + 'static,
    NR::Description: Eq + std::hash::Hash + Clone + Send + 'static,
    NR::Resource: Send + 'static,
    NR::Error: Send + 'static,
    NR::Diagnostic: Send + 'static,
    NR::Event: Send + 'static,
{
    fn submit(&mut self, description: &NR::Description) {
        if !self.pending.contains(description)
            && self
                .pool
                .submit(description, self.pending.len() - self.completed.len() + 1)
        {
            self.pending.insert(description.clone());
        }
    }

    fn take(&mut self, description: &NR::Description) -> LoadedNode<NR> {
        self.pending.remove(description);
        self.completed
            .remove(description)
            .expect("selected result is ready")
    }

    fn record(&mut self, result: LoadedNode<NR>) {
        if self.discarded.remove(&result.description) {
            self.pending.remove(&result.description);
        } else {
            self.completed.insert(result.description.clone(), result);
        }
    }

    fn discard(&mut self, description: &NR::Description) {
        if self.completed.remove(description).is_some() {
            self.pending.remove(description);
        } else if self.pending.contains(description) {
            self.discarded.insert(description.clone());
        }
    }

    // Keep candidates in discovery order until selection is committed. Waiting
    // for a particular result must not hide that node from subsequent updates.
    fn next<E, P: Ord + Clone>(
        &mut self,
        unresolved: &UnresolvedMap<NR::Description, P, E>,
        aliases: &mut HashMap<NR::Description, NR::Description>,
        nodes: &IndexMap<NR::Description, NodeIndex>,
        control: &PriorityControl<NR::Description, P>,
        wake: &Wake,
    ) -> NR::Description {
        loop {
            // Reset BEFORE inspecting results and priorities: earlier updates
            // are visible in those checks, and later notifications remain set.
            wake.reset();
            while let Some(result) = self.pool.try_receive() {
                self.record(result);
            }
            // Release the control lock before dispatch, which can propagate a
            // worker failure. A snapshot defines this scheduling decision.
            let overrides = control
                .shared
                .lock()
                .expect("priority control lock")
                .overrides
                .clone();
            let effective = |description, base| overrides.get(description).unwrap_or(base);
            let mut candidates = unresolved.iter();
            let (mut selected, (base, _)) = candidates.next().expect("nonempty frontier");
            let mut priority = effective(selected, base);
            for (description, (base, _)) in candidates {
                let next = effective(description, base);
                if next > priority {
                    selected = description;
                    priority = next;
                }
            }
            if canonicalize_description(selected, aliases) != *selected
                || nodes.contains_key(selected)
            {
                return selected.clone();
            }

            // Never commit more loads than worker slots. Work beyond that stays
            // in the frontier and can still be reordered by a priority update.
            // Cached results do not prevent an urgent node using an idle worker.
            self.submit(selected);
            for (description, (base, _)) in unresolved {
                if self.pending.len() >= self.pool.limit {
                    break;
                }
                if effective(description, base) == priority
                    && canonicalize_description(description, aliases) == *description
                    && !nodes.contains_key(description)
                {
                    self.submit(description);
                }
            }
            if self.completed.contains_key(selected) {
                return selected.clone();
            }
            // Updates and results set a private notification flag. The wait
            // atomically checks it and sleeps, tolerating spurious wakeups and
            // notifications arriving between the checks above and this wait.
            wake.wait();
        }
    }
}

impl<NR, H, E, P> GraphResolver<NR, H, E> for AsyncGraphResolverImpl<NR, H, E, P>
where
    NR: Resolver + Send + 'static,
    NR::Resource: Send + 'static,
    NR::Error: Send + 'static,
    NR::Diagnostic: Send + 'static,
    NR::Event: Send + 'static,
    H: GraphResolutionHandler<NR::Description, DiGraph<NR::Description, E>>
        + crate::ResolutionHandler<NR>,
    <H as crate::ResolutionHandler<NR>>::Item:
        GraphNodeResolution<P, NR::Description, E, NR::Error>,
    NR::Description: Eq + std::hash::Hash + Clone + Send + 'static,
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

        let wake = Arc::new(Wake::default());
        self.priority_control
            .shared
            .lock()
            .expect("priority control lock")
            .waiter = Some(wake.clone());
        let _listener = PriorityListener(self.priority_control.clone());
        let mut prefetch = Prefetch {
            pool: WorkerPool::new(
                self.make_resolver.clone(),
                self.max_concurrency,
                wake.clone(),
            ),
            pending: HashSet::new(),
            completed: HashMap::new(),
            discarded: HashSet::new(),
        };
        let mut state = GraphState::new(root_node.clone());
        while !state.unresolved.is_empty() {
            let description = prefetch.next(
                &state.unresolved,
                &mut state.aliases,
                &state.nodes,
                &self.priority_control,
                &wake,
            );
            let (priority, back_edges) = state.unresolved.shift_remove(&description).unwrap();
            let Some(back_edges) = state.begin(&description, priority, back_edges) else {
                prefetch.discard(&description);
                continue;
            };
            tracing::info!(target: "resolver", "Resolving node");
            let resolution = prefetch.take(&description).apply(handler);
            state.apply::<NR, H>(handler, description, back_edges, resolution);
        }
        // Join before the final callback, including loads made redundant by aliases.
        drop(prefetch);
        state.finish(handler, root_node)
    }
}

#[cfg(test)]
mod priority_tests {
    use super::*;
    use crate::ResolutionHandler;
    use std::{cmp::Ordering, convert::Infallible, time::Duration};

    struct CachedResolver;

    impl Resolver for CachedResolver {
        type Description = usize;
        type Resource = ();
        type Error = Infallible;
        type Diagnostic = ();
        type Event = ();

        fn resolve<H: ResolutionHandler<Self>>(
            &mut self,
            handler: &mut H,
            description: &usize,
        ) -> Result<H::Item, Infallible> {
            Ok(handler.handle_resolution(description, ()))
        }
    }

    type ComparisonGate = Arc<Mutex<Option<mpsc::Receiver<()>>>>;

    #[derive(Clone)]
    struct ObservedPriority(u8, mpsc::Sender<()>, Option<ComparisonGate>);

    impl PartialEq for ObservedPriority {
        fn eq(&self, other: &Self) -> bool {
            self.0 == other.0
        }
    }
    impl Eq for ObservedPriority {}
    impl PartialOrd for ObservedPriority {
        fn partial_cmp(&self, other: &Self) -> Option<Ordering> {
            Some(self.cmp(other))
        }
    }
    impl Ord for ObservedPriority {
        fn cmp(&self, other: &Self) -> Ordering {
            // Signal after selection has read its priority snapshot. An update
            // following this signal must remain observable by the later wait.
            let _ = self.1.send(());
            if let Some(gate) = &self.2
                && let Some(resume) = gate.lock().unwrap().take()
            {
                resume.recv_timeout(Duration::from_secs(5)).unwrap();
                // Code invoked by generic priority selection is allowed to use
                // the current thread's park token. Consume it without sleeping.
                thread::park_timeout(Duration::ZERO);
            }
            self.0.cmp(&other.0)
        }
    }

    #[test]
    fn priority_update_alone_wakes_selection_with_an_already_cached_result() {
        check_priority_wakeup(false, false);
    }

    #[test]
    fn priority_update_survives_comparison_consuming_the_thread_park_token() {
        check_priority_wakeup(true, false);
    }

    #[test]
    fn clearing_priority_alone_wakes_selection_with_an_already_cached_result() {
        check_priority_wakeup(false, true);
    }

    fn check_priority_wakeup(consume_park_token: bool, clear_override: bool) {
        let (resume_tx, resume_rx) = mpsc::channel();
        let gate = consume_park_token.then(|| Arc::new(Mutex::new(Some(resume_rx))));
        let (compared_tx, compared_rx) = mpsc::channel();
        let control = PriorityControl {
            shared: Arc::new(Mutex::new(PriorityState {
                overrides: HashMap::new(),
                waiter: None,
            })),
        };
        if clear_override {
            control.set_priority(2, ObservedPriority(0, compared_tx.clone(), gate.clone()));
        }
        let controller = control.clone();
        let (selected_tx, selected_rx) = mpsc::channel();
        let updated_priority = ObservedPriority(1, compared_tx.clone(), None);
        let wake = Arc::new(Wake::default());
        let thread_wake = wake.clone();
        let thread = thread::spawn(move || {
            control.shared.lock().unwrap().waiter = Some(thread_wake.clone());
            let _listener = PriorityListener(control.clone());
            // Both candidates are already pending. No real worker can wake the
            // scheduler and conceal a lost priority notification.
            let mut prefetch = Prefetch::<CachedResolver> {
                pool: WorkerPool::new(Arc::new(|| CachedResolver), 2, thread_wake.clone()),
                pending: HashSet::from([1, 2]),
                completed: HashMap::from([(2, LoadedNode::load(&mut CachedResolver, 2))]),
                discarded: HashSet::new(),
            };
            let unresolved: UnresolvedMap<_, _, ()> = IndexMap::from([
                (
                    1,
                    (
                        ObservedPriority(0, compared_tx.clone(), gate.clone()),
                        Vec::new(),
                    ),
                ),
                (
                    2,
                    (
                        ObservedPriority(u8::from(clear_override), compared_tx, gate),
                        Vec::new(),
                    ),
                ),
            ]);
            let selected = prefetch.next(
                &unresolved,
                &mut HashMap::new(),
                &IndexMap::new(),
                &control,
                &thread_wake,
            );
            selected_tx.send(selected).unwrap();
        });
        compared_rx.recv_timeout(Duration::from_secs(5)).unwrap();
        if clear_override {
            controller.clear_priority(&2);
        } else {
            controller.set_priority(2, updated_priority);
        }
        if consume_park_token {
            resume_tx.send(()).unwrap();
        }
        let selected = selected_rx.recv_timeout(Duration::from_secs(5));
        // Let a deliberately broken wakeup implementation exit before failing
        // the assertion, so this regression cannot strand the test runner.
        if selected.is_err() {
            wake.notify();
        }
        thread.join().unwrap();
        assert_eq!(selected.unwrap(), 2);
    }
}
