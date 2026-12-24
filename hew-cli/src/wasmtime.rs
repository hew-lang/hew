//! Shared Wasmtime command for the CLI and its integration tests.

use std::path::PathBuf;
use std::process::{Command, Stdio};

/// Set up the engine before adding a program's host grants and arguments.
pub(crate) fn run_command() -> Option<Command> {
    run_command_with_stack(ENGINE_STACK_BYTES)
}

/// Stack reserved for the engine and the host callbacks it invokes.
const ENGINE_STACK_BYTES: u32 = 64 << 20;

/// [`run_command`] with a stack reservation other than [`ENGINE_STACK_BYTES`].
pub(crate) fn run_command_with_stack(engine_stack: u32) -> Option<Command> {
    let mut command = Command::new(find_wasmtime()?);
    command.arg("run");
    reserve_engine_stack(&mut command, engine_stack);
    Some(command)
}

/// Give wasmtime enough native stack that a module's own entry checks, which
/// guard its 1 MiB linear-memory stack, fail a deep recursion with
/// `StackOverflow` before the engine's call-stack limit traps the instance
/// (HEW-SPEC-2026 §2.2). The child's main thread may grow to
/// `engine_stack` bytes, and wasm may use three quarters of it.
#[cfg(unix)]
fn reserve_engine_stack(command: &mut Command, engine_stack: u32) {
    use std::os::unix::process::CommandExt;

    let mut limit = libc::rlimit {
        rlim_cur: 0,
        rlim_max: 0,
    };
    // SAFETY: `limit` is valid writable storage for one rlimit.
    if unsafe { libc::getrlimit(libc::RLIMIT_STACK, &raw mut limit) } != 0 {
        return;
    }
    let engine_stack = libc::rlim_t::from(engine_stack);
    let available = if limit.rlim_max == libc::RLIM_INFINITY {
        engine_stack
    } else {
        limit.rlim_max.min(engine_stack)
    };
    if limit.rlim_cur != libc::RLIM_INFINITY && limit.rlim_cur < available {
        let raised = libc::rlimit {
            rlim_cur: available,
            rlim_max: limit.rlim_max,
        };
        // SAFETY: setrlimit is async-signal-safe and touches only the child's
        // own limits between fork and exec.
        unsafe {
            command.pre_exec(move || {
                if libc::setrlimit(libc::RLIMIT_STACK, &raw const raised) != 0 {
                    return Err(std::io::Error::last_os_error());
                }
                Ok(())
            });
        }
    }
    let usable = if limit.rlim_cur == libc::RLIM_INFINITY {
        engine_stack
    } else {
        available.max(limit.rlim_cur)
    };
    command
        .arg("-W")
        .arg(format!("max-wasm-stack={}", usable / 4 * 3));
}

/// Wasmtime's asynchronous execution owns its stack on Windows. Provision
/// that allocation explicitly: the default Wasm limit can trap before Hew's
/// linear-memory stack checks, bypassing actor cleanup and supervision.
#[cfg(not(unix))]
fn reserve_engine_stack(command: &mut Command, engine_stack: u32) {
    command
        .arg("-W")
        .arg(format!("max-wasm-stack={}", engine_stack / 4 * 3))
        .arg("-W")
        .arg(format!("async-stack-size={engine_stack}"));
}

pub(crate) fn find_wasmtime() -> Option<PathBuf> {
    if tool_available("wasmtime") {
        return Some(PathBuf::from("wasmtime"));
    }

    let binary_name = format!("wasmtime{}", std::env::consts::EXE_SUFFIX);
    [std::env::var_os("HOME"), std::env::var_os("USERPROFILE")]
        .into_iter()
        .flatten()
        .map(PathBuf::from)
        .map(|home| home.join(".wasmtime/bin").join(&binary_name))
        .find(|candidate| candidate.exists())
}

fn tool_available(name: &str) -> bool {
    Command::new(name)
        .arg("--version")
        .stdout(Stdio::null())
        .stderr(Stdio::null())
        .status()
        .is_ok_and(|status| status.success())
}
