//! Compile phase times, printed when `HEW_MEASURE_TIMINGS` is set.

use std::time::Instant;

/// Prints how long a phase took when it goes out of scope. The phases do not
/// overlap, so their sum compares to the time of the whole command.
#[derive(Debug)]
#[must_use = "the phase ends when this is dropped"]
pub struct Phase(Option<(&'static str, Instant)>);

impl Phase {
    /// Start measuring `name`.
    pub fn start(name: &'static str) -> Self {
        Self(std::env::var_os("HEW_MEASURE_TIMINGS").map(|_| (name, Instant::now())))
    }
}

impl Drop for Phase {
    fn drop(&mut self) {
        if let Some((name, start)) = self.0 {
            eprintln!(
                "hew measure: {name} {:.3} ms",
                start.elapsed().as_secs_f64() * 1_000.0
            );
        }
    }
}
