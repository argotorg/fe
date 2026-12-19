//! Process-wide resource-loading policy for newly started dependency graphs.

use std::{
    num::NonZeroUsize,
    sync::atomic::{AtomicUsize, Ordering},
};

use resolver::graph::DEFAULT_MAX_CONCURRENCY;

// Zero means no explicit override; the environment/default then supplies the limit.
static WORKER_LIMIT: AtomicUsize = AtomicUsize::new(0);

/// Sets the process-wide worker limit for future graph resolutions.
///
/// CLI frontends should configure this before starting compilation. `None` restores
/// the environment/default policy. In-progress graphs keep their existing limit.
/// This controls resource loading only; graph callbacks remain serial. WASM uses
/// the synchronous resolver regardless of this setting.
pub fn set_worker_limit(limit: Option<NonZeroUsize>) {
    WORKER_LIMIT.store(limit.map_or(0, NonZeroUsize::get), Ordering::Relaxed);
}

/// Returns the explicit override, a positive `FE_RESOLVER_MAX_CONCURRENCY`, or four.
pub fn worker_limit() -> usize {
    // Read the override first so an explicit CLI choice does not depend on the env.
    if let Some(limit) = NonZeroUsize::new(WORKER_LIMIT.load(Ordering::Relaxed)) {
        return limit.get();
    }
    environment_worker_limit(std::env::var("FE_RESOLVER_MAX_CONCURRENCY").ok().as_deref())
}

fn environment_worker_limit(value: Option<&str>) -> usize {
    value
        .and_then(|value| value.parse::<NonZeroUsize>().ok())
        .map_or(DEFAULT_MAX_CONCURRENCY, NonZeroUsize::get)
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn environment_limit_requires_a_positive_integer() {
        for value in [None, Some("0"), Some("-1"), Some("bad"), Some("")] {
            assert_eq!(environment_worker_limit(value), 4);
        }
        for workers in 1..=6 {
            assert_eq!(
                environment_worker_limit(Some(&workers.to_string())),
                workers
            );
        }
    }
}
