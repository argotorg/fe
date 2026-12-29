//! Typed resource-exhaustion causes, injectable budgets, and opt-in metrics
//! for quotation construction, scope closure, freezing, reflection evidence, and
//! generated-code lowering.

use std::cell::RefCell;
use std::fmt;

use common::generation::{FrozenDiagLabel, RequestKey};
use parser::TextRange;
use salsa::SalsaValue;
use url::Url;

use crate::analysis::semantic::SemOrigin;

pub const DEFAULT_MAX_CODE_DEPTH: usize = 32;
pub const DEFAULT_MAX_TYPE_DEPTH: usize = 32;
pub const DEFAULT_MAX_CODE_NODES: usize = 65_536;
pub const DEFAULT_MAX_CODE_STRING_BYTES: usize = 4 * 1024 * 1024;

/// Compiler phase that hit a resource bound.
#[derive(Clone, Copy, Debug, PartialEq, Eq, Hash, SalsaValue)]
pub enum ExhaustionPhase {
    QuoteConstruction,
    ScopeClosure,
    CodeCheck,
    CodeFreeze,
    TypeFreeze,
    CtfeExecution,
    TermForcing,
    ReflectionEvidence,
    GeneratedLowering,
}

impl fmt::Display for ExhaustionPhase {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        f.write_str(match self {
            Self::QuoteConstruction => "quote construction",
            Self::ScopeClosure => "scope closure",
            Self::CodeCheck => "code check",
            Self::CodeFreeze => "code freeze",
            Self::TypeFreeze => "type freeze",
            Self::CtfeExecution => "const evaluation",
            Self::TermForcing => "term forcing",
            Self::ReflectionEvidence => "reflection evidence",
            Self::GeneratedLowering => "generated lowering",
        })
    }
}

/// Specific metric whose limit was exceeded.
#[derive(Clone, Copy, Debug, PartialEq, Eq, Hash, SalsaValue)]
pub enum ExhaustionMetric {
    CodeDepth,
    TypeDepth,
    CodeNodes,
    ExpandedNodes,
    StringBytes,
    CtfeSteps,
    RecursionDepth,
    TermWork,
    ReflectionDepth,
    TypeNesting,
}

impl fmt::Display for ExhaustionMetric {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        f.write_str(match self {
            Self::CodeDepth => "code depth",
            Self::TypeDepth => "type depth",
            Self::CodeNodes => "code nodes",
            Self::ExpandedNodes => "expanded nodes",
            Self::StringBytes => "string bytes",
            Self::CtfeSteps => "CTFE steps",
            Self::RecursionDepth => "recursion depth",
            Self::TermWork => "term work",
            Self::ReflectionDepth => "reflection depth",
            Self::TypeNesting => "type nesting",
        })
    }
}

/// Structured cause carried when generation or compile-time evaluation hits a
/// resource limit.
#[derive(Clone, Debug, PartialEq, Eq, Hash, SalsaValue)]
pub struct ExhaustionCause<'db> {
    pub phase: ExhaustionPhase,
    pub metric: ExhaustionMetric,
    pub used: usize,
    pub allowed: usize,
    pub origin: SemOrigin<'db>,
    pub quote_site: Option<(Url, TextRange)>,
    pub parent_request: Option<RequestKey>,
}

impl<'db> ExhaustionCause<'db> {
    pub fn new(
        phase: ExhaustionPhase,
        metric: ExhaustionMetric,
        used: usize,
        allowed: usize,
        origin: SemOrigin<'db>,
    ) -> Self {
        Self {
            phase,
            metric,
            used,
            allowed,
            origin,
            quote_site: None,
            parent_request: None,
        }
    }

    pub fn with_quote_site(mut self, quote_site: Option<(Url, TextRange)>) -> Self {
        if quote_site.is_some() {
            self.quote_site = quote_site;
        }
        self
    }

    pub fn with_parent_request(mut self, request: RequestKey) -> Self {
        self.parent_request = Some(request);
        self
    }

    pub fn format_message(&self) -> String {
        let headline = match (self.phase, self.metric) {
            (_, ExhaustionMetric::TypeDepth)
            | (ExhaustionPhase::TypeFreeze, ExhaustionMetric::ExpandedNodes) => {
                "frozen type expansion limit exceeded"
            }
            (_, ExhaustionMetric::StringBytes) => "string literal byte limit exceeded",
            (
                ExhaustionPhase::ReflectionEvidence,
                ExhaustionMetric::CtfeSteps
                | ExhaustionMetric::ReflectionDepth
                | ExhaustionMetric::TypeNesting,
            )
            | (_, ExhaustionMetric::ReflectionDepth | ExhaustionMetric::TypeNesting) => {
                "reflection evidence limit exceeded"
            }
            (_, ExhaustionMetric::CodeDepth)
            | (_, ExhaustionMetric::CodeNodes)
            | (_, ExhaustionMetric::ExpandedNodes) => "quotation expansion limit exceeded",
            (_, ExhaustionMetric::CtfeSteps) => "const evaluation step limit exceeded",
            (_, ExhaustionMetric::RecursionDepth) => "const evaluation recursion limit exceeded",
            (_, ExhaustionMetric::TermWork) => "const term work limit exceeded",
        };
        format!(
            "{headline} (phase: {}, metric: {}, used {}, allowed {})",
            self.phase, self.metric, self.used, self.allowed
        )
    }

    pub fn secondary_labels(&self) -> Vec<FrozenDiagLabel> {
        self.quote_site
            .as_ref()
            .map(|(file, range)| FrozenDiagLabel {
                message: "innermost producing quotation reached here".into(),
                file: file.clone(),
                range: *range,
            })
            .into_iter()
            .collect()
    }
}

/// Injectable budgets for quotation and type freezing checks.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub struct GenerationBudgets {
    pub max_code_depth: usize,
    pub max_type_depth: usize,
    pub max_code_nodes: usize,
    pub max_code_string_bytes: usize,
}

impl Default for GenerationBudgets {
    fn default() -> Self {
        Self {
            max_code_depth: DEFAULT_MAX_CODE_DEPTH,
            max_type_depth: DEFAULT_MAX_TYPE_DEPTH,
            max_code_nodes: DEFAULT_MAX_CODE_NODES,
            max_code_string_bytes: DEFAULT_MAX_CODE_STRING_BYTES,
        }
    }
}

thread_local! {
    #[cfg(any(test, feature = "testutils"))]
    static ACTIVE_BUDGETS: RefCell<Option<GenerationBudgets>> = const { RefCell::new(None) };
    static ACTIVE_METRICS: RefCell<Option<GenerationMetrics>> = const { RefCell::new(None) };
}

pub fn current_generation_budgets() -> GenerationBudgets {
    #[cfg(any(test, feature = "testutils"))]
    {
        ACTIVE_BUDGETS.with(|slot| slot.borrow().unwrap_or_default())
    }
    #[cfg(not(any(test, feature = "testutils")))]
    {
        GenerationBudgets::default()
    }
}

/// Runs `f` with overridden generation budgets on the current thread.
///
/// Test-only instrumentation: callers must scope overrides to an isolated
/// database lifetime because Salsa queries do not track thread-local budgets.
#[cfg(any(test, feature = "testutils"))]
pub fn with_generation_budgets<R>(budgets: GenerationBudgets, f: impl FnOnce() -> R) -> R {
    struct Reset(Option<GenerationBudgets>);
    impl Drop for Reset {
        fn drop(&mut self) {
            ACTIVE_BUDGETS.with(|slot| *slot.borrow_mut() = self.0);
        }
    }
    let prev = ACTIVE_BUDGETS.with(|slot| slot.borrow_mut().replace(budgets));
    let _reset = Reset(prev);
    f()
}

/// Opt-in thread-local counters collected outside fragment equality and hashing.
#[derive(Clone, Copy, Debug, Default, PartialEq, Eq)]
pub struct GenerationMetrics {
    pub code_checks: usize,
    pub code_nodes_visited: usize,
    pub max_code_depth_seen: usize,
    pub type_nodes_visited: usize,
    pub max_type_depth_seen: usize,
    pub scope_closures: usize,
    pub quote_constructions: usize,
    pub frozen_lowerings: usize,
    pub ctfe_steps: usize,
}

/// Runs `f` while collecting [`GenerationMetrics`] on the current thread.
///
/// Nested scopes are exclusive and thread-local: work recorded inside an inner
/// scope does not accumulate into an enclosing scope.
pub fn with_generation_metrics<R>(f: impl FnOnce() -> R) -> (R, GenerationMetrics) {
    struct Reset(Option<GenerationMetrics>);
    impl Drop for Reset {
        fn drop(&mut self) {
            ACTIVE_METRICS.with(|slot| *slot.borrow_mut() = self.0);
        }
    }
    let prev = ACTIVE_METRICS.with(|slot| slot.borrow_mut().replace(GenerationMetrics::default()));
    let _reset = Reset(prev);
    let value = f();
    let metrics = ACTIVE_METRICS.with(|slot| slot.borrow().unwrap_or_default());
    (value, metrics)
}

pub(crate) fn record_code_check(nodes_visited: usize, max_depth_seen: usize) {
    ACTIVE_METRICS.with(|slot| {
        if let Some(metrics) = slot.borrow_mut().as_mut() {
            metrics.code_checks = metrics.code_checks.saturating_add(1);
            metrics.code_nodes_visited = metrics.code_nodes_visited.saturating_add(nodes_visited);
            metrics.max_code_depth_seen = metrics.max_code_depth_seen.max(max_depth_seen);
        }
    });
}

pub(crate) fn record_type_visit(depth: usize) {
    ACTIVE_METRICS.with(|slot| {
        if let Some(metrics) = slot.borrow_mut().as_mut() {
            metrics.type_nodes_visited = metrics.type_nodes_visited.saturating_add(1);
            metrics.max_type_depth_seen = metrics.max_type_depth_seen.max(depth);
        }
    });
}

pub(crate) fn record_scope_closure() {
    ACTIVE_METRICS.with(|slot| {
        if let Some(metrics) = slot.borrow_mut().as_mut() {
            metrics.scope_closures = metrics.scope_closures.saturating_add(1);
        }
    });
}

pub(crate) fn record_quote_construction() {
    ACTIVE_METRICS.with(|slot| {
        if let Some(metrics) = slot.borrow_mut().as_mut() {
            metrics.quote_constructions = metrics.quote_constructions.saturating_add(1);
        }
    });
}

pub(crate) fn record_frozen_lowering() {
    ACTIVE_METRICS.with(|slot| {
        if let Some(metrics) = slot.borrow_mut().as_mut() {
            metrics.frozen_lowerings = metrics.frozen_lowerings.saturating_add(1);
        }
    });
}

pub(crate) fn record_ctfe_steps(steps: usize) {
    ACTIVE_METRICS.with(|slot| {
        if let Some(metrics) = slot.borrow_mut().as_mut() {
            metrics.ctfe_steps = metrics.ctfe_steps.saturating_add(steps);
        }
    });
}

#[cfg(not(target_arch = "wasm32"))]
pub(crate) fn maybe_trace_request(request: &RequestKey, label: &str) {
    use std::io::Write;
    static ENABLED: std::sync::OnceLock<bool> = std::sync::OnceLock::new();
    if *ENABLED.get_or_init(|| std::env::var_os("FE_META_TRACE").is_some_and(|v| v == "1")) {
        let _ = writeln!(
            std::io::stderr(),
            "[fe-meta] {label} {} {:?} {:?}",
            request.file,
            request.kind,
            request.range
        );
    }
}

#[cfg(target_arch = "wasm32")]
pub(crate) fn maybe_trace_request(_request: &RequestKey, _label: &str) {}

#[cfg(test)]
mod tests {
    use super::*;
    use std::panic::{AssertUnwindSafe, catch_unwind};

    #[test]
    fn budget_and_metric_guards_restore_on_unwind_and_nesting() {
        let base = GenerationBudgets::default();
        assert_eq!(current_generation_budgets(), base);

        let outer = GenerationBudgets {
            max_code_depth: 5,
            ..base
        };
        let inner = GenerationBudgets {
            max_code_depth: 2,
            ..base
        };
        with_generation_budgets(outer, || {
            assert_eq!(current_generation_budgets().max_code_depth, 5);
            let panicked = catch_unwind(AssertUnwindSafe(|| {
                with_generation_budgets(inner, || {
                    assert_eq!(current_generation_budgets().max_code_depth, 2);
                    panic!("unwind budget guard");
                });
            }));
            assert!(panicked.is_err());
            assert_eq!(current_generation_budgets().max_code_depth, 5);
        });
        assert_eq!(current_generation_budgets(), base);

        let ((), outer_metrics) = with_generation_metrics(|| {
            record_ctfe_steps(3);
            let panicked = catch_unwind(AssertUnwindSafe(|| {
                with_generation_metrics(|| {
                    record_ctfe_steps(10);
                    panic!("unwind metrics guard");
                });
            }));
            assert!(panicked.is_err());
            record_ctfe_steps(4);
        });
        assert_eq!(outer_metrics.ctfe_steps, 7);
    }
}
