//! Bounded symbolic execution of Fe test functions in unoptimized Sonatina IR.
mod exec;
mod solver;

pub use exec::{Outcome, Replay, Trace, check};
