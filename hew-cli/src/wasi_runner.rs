//! Bounded `wasmtime` wrapper for `hew run --target wasm32-wasi`.

use std::path::Path;
use std::process::ExitStatus;
use std::time::Duration;

pub(crate) enum WasiRunOutcome {
    Exited(ExitStatus),
    Timeout,
}

pub(crate) fn run_module(
    module_path: &Path,
    program_args: &[String],
    timeout: Option<Duration>,
    deterministic: Option<&str>,
) -> Result<WasiRunOutcome, String> {
    let mut command = crate::wasmtime::run_command().ok_or_else(|| {
        "cannot find wasmtime. Install wasmtime or add it to PATH to use `hew run --target wasm32-wasi`".to_string()
    })?;

    if let Some(config) = deterministic {
        command
            .arg("--env")
            .arg(format!("HEW_DETERMINISTIC={config}"));
    }
    command.arg(module_path);
    command.args(program_args);

    // Keep wasmtime in the terminal's foreground group so stdin remains
    // readable. The CLI owns only its direct process in this mode.
    let outcome = crate::process::run_command_interactive(&mut command, timeout, true)?;

    match outcome {
        crate::process::ChildWaitOutcome::Exited(status) => Ok(WasiRunOutcome::Exited(status)),
        crate::process::ChildWaitOutcome::Timeout => Ok(WasiRunOutcome::Timeout),
    }
}
