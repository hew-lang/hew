//! `hew eval`: run an expression, a script or an interactive prompt.
//!
//! An expression or a script becomes one program, compiled once and run with
//! the caller's streams. The prompt keeps its values in one long-lived process
//! where the platform allows it.

use std::path::{Path, PathBuf};
use std::time::Duration;

pub mod classify;
mod definitions;
mod outcome;
#[cfg(unix)]
mod persistent;
mod prompt;
mod script;
mod weave;
#[cfg(unix)]
mod worker;

pub(crate) use outcome::{describe_runtime_failure, EvalError};
use script::{Context, Script};

// ---------------------------------------------------------------------------
// JSON run contract
// ---------------------------------------------------------------------------

/// Machine-readable result of a single `hew eval --format json` invocation.
///
/// Emitted as a single JSON object on stdout with `--format json`.
/// The schema is stable within the `0.x` series; new optional fields may be
/// added without bumping the major version.
///
/// # Fields
///
/// - `status`      — `"ok"`, `"compile_error"`, or `"runtime_failure"`
/// - `stdout`      — program output captured from the child process (empty
///   string when the program produced no output or when a compile error
///   prevented execution)
/// - `stderr`      — runtime stderr captured from the child process (empty
///   string unless `status == "runtime_failure"`)
/// - `exit_code`   — child exit code; `0` on success or compile error,
///   non-zero on runtime failure
/// - `diagnostics` — compiler diagnostic text (non-empty only when
///   `status == "compile_error"`; empty string otherwise)
#[derive(Debug, serde::Serialize)]
pub struct EvalJsonOutput {
    pub status: EvalStatus,
    pub stdout: String,
    pub stderr: String,
    pub exit_code: i32,
    pub diagnostics: String,
}

/// Outcome category for [`EvalJsonOutput`].
#[derive(Debug, PartialEq, Eq, serde::Serialize)]
#[serde(rename_all = "snake_case")]
pub enum EvalStatus {
    Ok,
    CompileError,
    RuntimeFailure,
}

/// Resolve and validate an optional `--target` string for `hew eval`.
///
/// Returns `Ok(None)` when no target was supplied (native path).
/// Returns `Ok(Some(spec))` for the exact supported WASI targets
/// (`wasm32-wasi` and `wasm32-wasip1` both normalize to `wasm32-wasip1`).
/// Returns `Err(message)` for non-WASM explicit targets **and** wasi-shaped
/// triples that do not normalize to `wasm32-wasip1` (e.g.
/// `wasm32-unknown-unknown-wasi`).
fn resolve_eval_target(
    triple: Option<&str>,
) -> Result<Option<crate::target::ExecutionTarget>, String> {
    let target = match triple {
        None => return Ok(None),
        Some(t) => crate::target::ExecutionTarget::from_requested(Some(t))?,
    };
    // Only the canonical wasm32-wasip1 target (which wasm32-wasi also
    // normalizes to) is supported for eval.
    // Other wasi-shaped triples like `wasm32-unknown-unknown-wasi` parse as
    // WASM but do not normalize to wasm32-wasip1 and must be rejected.
    if target.is_wasi() && target.normalized_triple() == "wasm32-wasip1" {
        Ok(Some(target))
    } else {
        Err(format!(
            "`hew eval --target {}` is not supported. \
             Only `--target wasm32-wasi` is accepted; omit --target for native eval.",
            target.normalized_triple()
        ))
    }
}

/// What to run, and the name its diagnostics carry.
struct Input {
    source: String,
    label: String,
    /// Where imports resolve from.
    directory: PathBuf,
}

impl Input {
    /// The file or expression on the command line, or `None` for the prompt.
    fn from_args(args: &crate::args::EvalArgs) -> Option<Self> {
        let usage = |message: &str| -> ! {
            crate::failure::exit(crate::failure::Kind::Usage, message);
        };
        // One word ending in `.hew` is a script; Hew has no such expression.
        let named = match args.expr.as_slice() {
            [word]
                if word == "-"
                    || (Path::new(word)
                        .extension()
                        .is_some_and(|extension| extension == "hew")
                        && !word.contains(char::is_whitespace)) =>
            {
                Some(PathBuf::from(word))
            }
            _ => None,
        };
        let file = match (&args.file, named) {
            (Some(_), _) if !args.expr.is_empty() => {
                usage("give either an expression or a file, not both")
            }
            (Some(file), _) => file.clone(),
            (None, Some(file)) => file,
            (None, None) if args.expr.is_empty() => return None,
            (None, None) => {
                return Some(Self {
                    source: args.expr.join(" "),
                    label: "<eval>".into(),
                    directory: PathBuf::from("."),
                })
            }
        };
        if file.as_os_str() == "-" {
            if args.lines {
                usage("--lines reads its data from standard input; give the statements inline or in a file");
            }
            let mut source = String::new();
            std::io::Read::read_to_string(&mut std::io::stdin(), &mut source).unwrap_or_else(
                |error| {
                    crate::failure::exit(
                        crate::failure::Kind::File,
                        format!("cannot read standard input: {error}"),
                    )
                },
            );
            return Some(Self {
                source,
                label: "<stdin>".into(),
                directory: PathBuf::from("."),
            });
        }
        crate::package::require(&file).unwrap_or_else(|error| crate::failure::exit_with(&error));
        match Self::read(&file) {
            Ok(input) => Some(input),
            Err(error) => crate::failure::exit(crate::failure::Kind::File, error),
        }
    }

    fn read(file: &Path) -> Result<Self, String> {
        let label = file.display().to_string();
        let source = std::fs::read_to_string(file)
            .map_err(|error| format!("cannot read {label}: {error}"))?;
        let directory = match file.parent() {
            Some(parent) if parent != Path::new("") => parent.to_owned(),
            _ => PathBuf::from("."),
        };
        Ok(Self {
            source,
            label,
            directory,
        })
    }

    fn compile(
        &self,
        target: Option<&str>,
        lines: Option<ShowWrapper>,
    ) -> Result<outcome::Program, EvalError> {
        let context = Context::new(&self.directory, target);
        let mut script = Script::new(&self.source, &self.label)?;
        if lines.is_some() {
            script = script.for_each_line();
        }
        let checked = script.check(&context)?;
        if lines == Some(ShowWrapper(true)) {
            eprint!("{}", checked.listing);
        }
        checked.compile(&context)
    }
}

/// Whether `--lines` prints the program it runs.
#[derive(Clone, Copy, PartialEq, Eq)]
struct ShowWrapper(bool);

/// Run a script and return what it printed.
pub(crate) fn capture_file(file: &Path, timeout: Duration) -> Result<String, EvalError> {
    Input::read(file)
        .map_err(EvalError::Message)?
        .compile(None, None)?
        .capture(Some(timeout), std::process::Stdio::null())
}

/// Run the `hew eval` subcommand.
pub fn cmd_eval(args: &crate::args::EvalArgs) {
    let timeout = args.timeout.as_deref().map(|raw| {
        crate::util::parse_timeout(raw)
            .unwrap_or_else(|error| crate::failure::exit(crate::failure::Kind::Usage, error))
    });
    if let Err(error) = resolve_eval_target(args.target.as_deref()) {
        crate::failure::exit(crate::failure::Kind::Usage, error);
    }
    let target = args.target.as_deref();
    let Some(input) = Input::from_args(args) else {
        return run_prompt(args, timeout);
    };
    let lines = args.lines.then_some(ShowWrapper(args.show_wrapper));
    if args.format.is_json() {
        crate::diagnostic::start_diagnostic_capture();
        // `--lines` reads its data there; so may a script.
        let result = input
            .compile(target, lines)
            .and_then(|program| program.capture(timeout, std::process::Stdio::inherit()));
        let diagnostics = crate::diagnostic::finish_diagnostic_capture();
        emit_json_result(&eval_result_to_json(result, diagnostics));
    }
    let result = input
        .compile(target, lines)
        .and_then(|program| program.stream(timeout));
    if let Err(error) = result {
        exit_eval_error(error);
    }
}

fn run_prompt(args: &crate::args::EvalArgs, timeout: Option<Duration>) {
    let refuse = |message: String| -> ! {
        crate::failure::exit(crate::failure::Kind::Usage, message);
    };
    if args.lines {
        refuse("--lines needs the statements to run, inline or in a file".into());
    }
    if args.format.is_json() {
        refuse("--format json (or HEW_FORMAT=json) needs an expression or a file; the prompt prints text".into());
    }
    if let Some(target) = &args.target {
        refuse(format!(
            "the prompt runs on this machine only; give an expression or a file to run for {target}"
        ));
    }
    let context = Context::new(Path::new("."), None);
    match prompt::run(context, Path::new("."), timeout, args.quiet) {
        Ok(false) => {}
        Ok(true) => std::process::exit(1),
        Err(error) => crate::failure::exit(crate::failure::Kind::Command, error),
    }
}

fn emit_json_result(result: &EvalJsonOutput) -> ! {
    println!(
        "{}",
        serde_json::to_string(&result).expect("JSON serialization is infallible")
    );
    std::process::exit(i32::from(result.status != EvalStatus::Ok));
}

/// Convert a raw eval result into an [`EvalJsonOutput`].
///
/// `diagnostics` is the text captured via
/// [`crate::diagnostic::start_diagnostic_capture`] during the eval call; it
/// is non-empty only when a compile error was rendered.
fn eval_result_to_json(result: Result<String, EvalError>, diagnostics: String) -> EvalJsonOutput {
    match result {
        Ok(stdout) => EvalJsonOutput {
            status: EvalStatus::Ok,
            stdout,
            stderr: String::new(),
            exit_code: 0,
            diagnostics: String::new(),
        },
        Err(EvalError::RuntimeFailure {
            stdout,
            stderr,
            exit_code,
            signal,
        }) => {
            // A signal-killed child gets a synthesized description in
            // `diagnostics` so the cause is never empty; a child that exited
            // non-zero wrote its own diagnostic to stderr.
            let (stderr, diagnostics) = if stderr.is_empty() {
                let synth = format!("{}\n", outcome::describe_runtime_failure(exit_code, signal));
                (synth.clone(), synth)
            } else if signal.is_some() {
                // Signal-killed: synthesize the user-facing description for
                // `diagnostics`.
                let synth = format!("{}\n", outcome::describe_runtime_failure(exit_code, signal));
                (stderr, synth)
            } else {
                (stderr, String::new())
            };
            EvalJsonOutput {
                status: EvalStatus::RuntimeFailure,
                stdout,
                stderr,
                exit_code,
                diagnostics,
            }
        }
        Err(EvalError::Reported) => EvalJsonOutput {
            status: EvalStatus::CompileError,
            stdout: String::new(),
            stderr: String::new(),
            exit_code: 0,
            diagnostics,
        },
        Err(EvalError::Ended(_)) => unreachable!("JSON output captures the program"),
        Err(EvalError::Message(message)) => EvalJsonOutput {
            status: EvalStatus::CompileError,
            stdout: String::new(),
            stderr: String::new(),
            exit_code: 0,
            diagnostics: message,
        },
    }
}

fn exit_eval_error(error: EvalError) -> ! {
    match error {
        EvalError::Message(message) => {
            crate::failure::exit(crate::failure::Kind::Command, message);
        }
        EvalError::Ended(end) => crate::process::exit_as_program(end),
        EvalError::RuntimeFailure { .. } => unreachable!("only JSON output captures a program"),
        EvalError::Reported => std::process::exit(1),
    }
}

#[cfg(test)]
mod target_validation_tests {
    use super::resolve_eval_target;

    #[test]
    fn no_target_is_native() {
        assert!(resolve_eval_target(None).unwrap().is_none());
    }

    #[test]
    fn wasm32_wasi_is_accepted() {
        let spec = resolve_eval_target(Some("wasm32-wasi"))
            .expect("wasm32-wasi should be accepted")
            .expect("should return Some");
        assert!(spec.is_wasi());
    }

    #[test]
    fn wasm32_wasip1_is_accepted() {
        let spec = resolve_eval_target(Some("wasm32-wasip1"))
            .expect("wasm32-wasip1 should be accepted")
            .expect("should return Some");
        assert!(spec.is_wasi());
    }

    #[test]
    fn native_cross_target_is_rejected() {
        let err = resolve_eval_target(Some("x86_64-unknown-linux-gnu"))
            .expect_err("native cross-target should be rejected");
        assert!(
            err.contains("not supported"),
            "expected 'not supported' in error: {err}"
        );
        assert!(
            err.contains("x86_64"),
            "expected target triple in error: {err}"
        );
    }

    #[test]
    fn aarch64_apple_darwin_is_rejected() {
        let err = resolve_eval_target(Some("aarch64-apple-darwin"))
            .expect_err("native target should be rejected");
        assert!(
            err.contains("not supported"),
            "expected 'not supported' in error: {err}"
        );
    }

    #[test]
    fn wasi_like_but_unsupported_triple_is_rejected() {
        // wasm32-unknown-unknown-wasi parses as WASM (contains "wasi") but
        // does not normalize to wasm32-wasip1, so it must be rejected up front
        // rather than silently falling through to a broken eval path.
        let err = resolve_eval_target(Some("wasm32-unknown-unknown-wasi"))
            .expect_err("unsupported wasi-like triple should be rejected");
        assert!(
            err.contains("not supported"),
            "expected 'not supported' in error: {err}"
        );
    }
}
