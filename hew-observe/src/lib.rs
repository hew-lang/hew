//! Actor observer for debugging Hew actor systems.
//!
//! Connects to a running Hew program's profiler HTTP endpoint
//! (enabled via `HEW_PPROF=:port` or `HEW_PPROF=auto`). [`engine`] reads and
//! joins its actors, waits, messages and crashes; the `terminal` feature adds
//! the display that `hew observe` draws.

pub mod engine;
#[cfg(feature = "terminal")]
mod terminal;
#[cfg(feature = "terminal")]
mod tui;

#[cfg(feature = "terminal")]
pub use terminal::{require_terminal, run, run_launched, run_recorded, Options, Outcome};
