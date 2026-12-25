//! `hew live`: run a program and replace its code each time a source changes.
//!
//! The program runs as a child process. Each change is compiled as a whole new
//! version of the program into a shared module, and the running process loads
//! it. [`change`] decides whether the new version fits the data the program
//! already holds; the runtime only swaps what this command tells it to.

#[cfg(unix)]
mod change;
#[cfg(unix)]
mod outline;
#[cfg(unix)]
mod program;
#[cfg(unix)]
mod saves;

use std::path::PathBuf;

#[cfg(unix)]
pub(crate) use program::run;

#[derive(Debug, clap::Args)]
pub struct LiveArgs {
    /// Input .hew file, or a package directory. Omit it to run the package
    /// enclosing the current directory.
    pub input: Option<PathBuf>,
    /// Optimization level: `2` (default) or `0`, which compiles fastest.
    #[arg(long = "opt-level", value_parser = ["0", "2"], default_value = "2", value_name = "LEVEL")]
    pub opt_level: String,
    /// Restart the program by itself when a change, or part of one, cannot be
    /// applied while it runs. Actors start again with fresh state.
    #[arg(long)]
    pub restart: bool,
    /// Enable the built-in runtime profiler, as `hew run --profile` does.
    #[arg(long)]
    pub profile: bool,
    /// Run this member of the enclosing workspace, by package name.
    #[arg(long, short = 'p', value_name = "NAME", conflicts_with = "input")]
    pub package: Option<String>,
    #[command(flatten)]
    pub common: crate::args::CommonBuildArgs,
    /// Arguments to pass to the compiled program (after --).
    #[arg(last = true)]
    pub program_args: Vec<String>,
}
