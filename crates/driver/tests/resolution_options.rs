//! Use subprocesses so process-wide settings and environment changes cannot leak
//! into concurrently running driver tests.
use std::{num::NonZeroUsize, process::Command};

use fe_driver as driver;

#[test]
fn worker_limit_precedence_and_reset() {
    if let Ok(expected) = std::env::var("FE_TEST_EXPECTED_WORKERS") {
        let expected: usize = expected.parse().unwrap();
        assert_eq!(driver::resolution::worker_limit(), expected);
        driver::resolution::set_worker_limit(NonZeroUsize::new(6));
        assert_eq!(driver::resolution::worker_limit(), 6);
        driver::resolution::set_worker_limit(None);
        assert_eq!(driver::resolution::worker_limit(), expected);
        return;
    }

    for (env, expected) in [(None, 4), (Some("2"), 2), (Some("0"), 4), (Some("bad"), 4)] {
        let mut command = Command::new(std::env::current_exe().unwrap());
        command
            .args(["--exact", "worker_limit_precedence_and_reset"])
            .env("FE_TEST_EXPECTED_WORKERS", expected.to_string())
            .env_remove("FE_RESOLVER_MAX_CONCURRENCY");
        if let Some(value) = env {
            command.env("FE_RESOLVER_MAX_CONCURRENCY", value);
        }
        let output = command.output().unwrap();
        assert!(output.status.success(), "{output:?}");
    }
}
