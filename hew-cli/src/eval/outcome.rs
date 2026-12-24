//! Building an evaluated program, running it, and what can go wrong.

use std::path::PathBuf;
use std::process::{Command, Stdio};
use std::time::Duration;

use crate::process::{BinaryRunOutcome, ChildWaitOutcome, ProgramEnd};

use super::script::Context;

/// Stands in for "no limit" where a bounded wait is required.
const UNLIMITED: Duration = Duration::from_secs(u32::MAX as u64);

#[derive(Debug)]
pub(crate) enum EvalError {
    /// The diagnostics are already on stderr, or captured for JSON.
    Reported,
    Message(String),
    /// The program ran with the caller's streams and ended this way.
    Ended(ProgramEnd),
    /// The captured program exited non-zero.
    RuntimeFailure {
        stdout: String,
        stderr: String,
        exit_code: i32,
        /// Terminating signal (e.g. `8` for `SIGFPE`) when the child was
        /// killed by a signal rather than exiting normally. Used to synthesize
        /// a message when the child produced no stderr of its own.
        signal: Option<i32>,
    },
}

/// A compiled program in a temporary directory of its own.
pub(super) struct Program {
    _directory: crate::run_temp::RunTempDir,
    binary: PathBuf,
    wasi: bool,
}

impl Program {
    pub fn build(
        state: &hew_compile::ProgramFrontendState,
        context: &Context,
    ) -> Result<Self, EvalError> {
        let target = crate::target::TargetSpec::from_requested(context.target.as_deref())
            .map_err(EvalError::Message)?;
        let directory = crate::run_temp::create("eval").map_err(|error| {
            EvalError::Message(format!("cannot create a temporary directory: {error}"))
        })?;
        let wasi = target.is_wasm();
        let binary = directory.path().join(if wasi {
            "eval.wasm".into()
        } else {
            format!("eval{}", crate::platform::exe_suffix())
        });
        // Input that is not a file belongs to the package it runs in.
        let source = context.directory.join("input.hew");
        let inputs = crate::native_link::ProgramInputs::collect(
            &state.program,
            &source,
            &context.frontend_options()?.std_roots(),
        )
        .map_err(EvalError::Message)?;
        crate::build_checked_program(state, &target, &inputs, &binary)
            .map_err(|_channel| EvalError::Reported)?;
        Ok(Self {
            _directory: directory,
            binary,
            wasi,
        })
    }

    fn command(&self) -> Result<Command, EvalError> {
        if !self.wasi {
            return Ok(Command::new(&self.binary));
        }
        let mut command = crate::wasmtime::run_command()
            .ok_or_else(|| EvalError::Message("cannot find wasmtime to run WASI code".into()))?;
        command.arg(&self.binary);
        Ok(command)
    }

    /// Run with the caller's stdin, stdout and stderr.
    pub fn stream(&self, timeout: Option<Duration>) -> Result<(), EvalError> {
        let mut command = self.command()?;
        let run = if self.wasi {
            crate::process::run_command_interactive
        } else {
            crate::process::run_program_interactive
        };
        match run(&mut command, timeout, true).map_err(EvalError::Message)? {
            ChildWaitOutcome::Timeout => Err(timed_out(timeout)),
            ChildWaitOutcome::Exited(status) if status.success() => Ok(()),
            ChildWaitOutcome::Exited(status) => Err(EvalError::Ended(ProgramEnd::of(status))),
        }
    }

    /// Run and return what the program wrote to stdout.
    pub fn capture(&self, timeout: Option<Duration>, stdin: Stdio) -> Result<String, EvalError> {
        let mut command = self.command()?;
        command.stdin(stdin);
        let outcome =
            crate::process::run_command_captured(&mut command, timeout.unwrap_or(UNLIMITED))
                .map_err(EvalError::Message)?;
        match outcome {
            BinaryRunOutcome::Success { stdout } => Ok(normalize_captured_output(&stdout)),
            BinaryRunOutcome::Failed {
                stdout,
                stderr,
                exit_code,
                signal,
            } => Err(EvalError::RuntimeFailure {
                stdout: normalize_captured_output(&stdout),
                stderr: normalize_captured_output(&stderr),
                exit_code,
                signal,
            }),
            BinaryRunOutcome::Timeout { .. } => Err(timed_out(timeout)),
        }
    }
}

fn timed_out(timeout: Option<Duration>) -> EvalError {
    EvalError::Message(format!(
        "evaluation timed out after {}",
        crate::process::format_timeout(timeout.unwrap_or(UNLIMITED))
    ))
}

/// Synthesize a user-facing message for a runtime failure whose child produced
/// no stderr of its own.
///
/// A signal-killed child (e.g. `1 / 0` raising `SIGFPE`) reports no exit code
/// and writes nothing to stderr, so without this the failure surfaces as a bare
/// non-zero exit with no explanation. Naming the signal — and, for the common
/// arithmetic trap, the divide-by-zero cause — turns a silent failure into an
/// actionable one.
///
/// Windows has no signals: a hardware trap (e.g. `1 / 0`) is delivered as an
/// NTSTATUS exit code rather than via [`terminating_signal`], which is `None`
/// there. The exit-code path therefore also maps the common NTSTATUS exception
/// codes to the same named causes so the failure is just as actionable as the
/// Unix signal path. The codes are matched on their `u32` bit pattern because
/// they arrive as a signed `i32` (e.g. `0xC000_0094` is `-1073741676`).
pub(crate) fn describe_runtime_failure(exit_code: i32, signal: Option<i32>) -> String {
    if let Some(sig) = signal {
        let detail = match sig {
            4 => "SIGILL (illegal instruction; for a Hew program usually a runtime safety trap such as divide-by-zero, integer overflow, a bounds check, or a failed wire decode of malformed bytes)",
            5 => "SIGTRAP (runtime trap; for a Hew program usually divide-by-zero, integer overflow, a bounds check, or a failed wire decode of malformed bytes)",
            6 => "SIGABRT (abort)",
            8 => "SIGFPE (arithmetic exception, e.g. divide-by-zero)",
            10 => "SIGBUS (bus error)",
            11 => "SIGSEGV (segmentation fault)",
            _ => "",
        };
        if detail.is_empty() {
            format!("runtime error: program terminated by signal {sig}")
        } else {
            format!("runtime error: program terminated by signal {sig} — {detail}")
        }
    } else if let Some(detail) = describe_ntstatus_exit(exit_code) {
        format!("runtime error: program exited with status {exit_code} — {detail}")
    } else {
        format!("runtime error: program exited with status {exit_code}")
    }
}

/// Map a Windows NTSTATUS exception code (delivered as a process exit code) to
/// a named cause, mirroring the Unix signal wording.
///
/// Only the codes that a Hew program's runtime traps can produce are named:
/// the integer arithmetic faults plus the two memory faults. The high nibble
/// `0xC` (NTSTATUS severity ERROR) makes these bit patterns unambiguous against
/// the small non-zero exit codes a process picks for ordinary failures, so the
/// mapping is safe to apply on every platform.
fn describe_ntstatus_exit(exit_code: i32) -> Option<&'static str> {
    match exit_code.cast_unsigned() {
        0xC000_0094 => Some("integer divide-by-zero (arithmetic trap)"),
        0xC000_0095 => Some("integer overflow (arithmetic trap)"),
        0xC000_0005 => Some("access violation (invalid memory access)"),
        // A Hew safety trap (divide-by-zero, integer overflow) lowered through
        // LLVM commonly surfaces on Windows as an illegal instruction (`ud2`),
        // mirroring the Unix SIGILL arm: name the likely arithmetic cause.
        0xC000_001D => Some(
            "illegal instruction (for a Hew program usually a runtime safety trap \
             such as divide-by-zero or integer overflow)",
        ),
        _ => None,
    }
}

fn normalize_captured_output(output: &str) -> String {
    output.replace("\r\n", "\n")
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn describe_runtime_failure_names_arithmetic_signal() {
        // SIGFPE (8) is x86's divide-by-zero trap.
        let msg = describe_runtime_failure(1, Some(8));
        assert!(msg.contains("signal 8"), "missing signal number: {msg}");
        assert!(msg.contains("divide-by-zero"), "missing cause: {msg}");
    }

    #[test]
    fn describe_runtime_failure_names_trap_signal() {
        // SIGTRAP (5) is the ARM divide-by-zero / safety-trap path.
        let msg = describe_runtime_failure(1, Some(5));
        assert!(msg.contains("signal 5"), "missing signal number: {msg}");
        assert!(msg.contains("divide-by-zero"), "missing cause: {msg}");
    }

    #[test]
    fn describe_runtime_failure_falls_back_to_exit_code() {
        let msg = describe_runtime_failure(42, None);
        assert!(msg.contains("status 42"), "missing exit code: {msg}");
    }

    #[test]
    fn describe_runtime_failure_names_windows_divide_by_zero_exit() {
        // Windows delivers `1 / 0` as NTSTATUS 0xC0000094
        // (STATUS_INTEGER_DIVIDE_BY_ZERO), surfaced as the signed exit code
        // -1073741676 with no terminating signal. The cause must still be named.
        let msg = describe_runtime_failure(0xC000_0094u32.cast_signed(), None);
        assert!(msg.contains("runtime error"), "missing prefix: {msg}");
        assert!(
            msg.contains("divide-by-zero") || msg.contains("arithmetic"),
            "missing cause: {msg}"
        );
    }

    #[test]
    fn describe_runtime_failure_names_windows_integer_overflow_exit() {
        // 0xC0000095 = STATUS_INTEGER_OVERFLOW.
        let msg = describe_runtime_failure(0xC000_0095u32.cast_signed(), None);
        assert!(msg.contains("runtime error"), "missing prefix: {msg}");
        assert!(msg.contains("arithmetic"), "missing cause: {msg}");
    }

    #[test]
    fn describe_runtime_failure_names_windows_access_violation_exit() {
        // 0xC0000005 = STATUS_ACCESS_VIOLATION.
        let msg = describe_runtime_failure(0xC000_0005u32.cast_signed(), None);
        assert!(msg.contains("runtime error"), "missing prefix: {msg}");
        assert!(msg.contains("access violation"), "missing cause: {msg}");
    }

    #[test]
    fn describe_runtime_failure_names_windows_illegal_instruction_exit() {
        // 0xC000001D = STATUS_ILLEGAL_INSTRUCTION (signed exit code -1073741795).
        // This is what Windows actually reports for `eval "1 / 0"` because the
        // safety trap lowers to `ud2`, so the message must satisfy the e2e
        // assertion (runtime error + arithmetic/divide-by-zero/signal cause).
        let msg = describe_runtime_failure(0xC000_001Du32.cast_signed(), None);
        assert_eq!(
            0xC000_001Du32.cast_signed(),
            -1_073_741_795,
            "code/decimal mismatch"
        );
        assert!(msg.contains("runtime error"), "missing prefix: {msg}");
        assert!(msg.contains("illegal instruction"), "missing cause: {msg}");
        assert!(
            msg.contains("divide-by-zero") || msg.contains("arithmetic") || msg.contains("signal"),
            "must satisfy the e2e cause assertion: {msg}"
        );
    }

    #[test]
    fn describe_runtime_failure_ordinary_exit_code_is_not_misclassified() {
        // A plain non-zero exit code must not pick up an NTSTATUS cause.
        let msg = describe_runtime_failure(1, None);
        assert!(msg.contains("status 1"), "missing exit code: {msg}");
        assert!(!msg.contains("arithmetic"), "false positive cause: {msg}");
        assert!(
            !msg.contains("divide-by-zero"),
            "false positive cause: {msg}"
        );
    }

    #[test]
    fn captured_output_uses_unix_line_endings() {
        assert_eq!(
            normalize_captured_output("line1\r\nline2\r\n"),
            "line1\nline2\n"
        );
    }
}
