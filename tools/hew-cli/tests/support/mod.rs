#![allow(
    dead_code,
    reason = "shared integration-test helpers are not used by every test target"
)]

pub mod distributed;
pub mod http_canned;
pub mod leak_slope;
#[path = "../../src/wasmtime.rs"]
pub mod wasmtime;

use hew_testutil::{BoundedExecError, DEFAULT_COMPILE_TIMEOUT, DEFAULT_EXEC_TIMEOUT};
use std::ffi::OsStr;
use std::path::{Path, PathBuf};
use std::process::{Command, Output};
use std::sync::OnceLock;

static CODEGEN_STATUS: OnceLock<Result<(), String>> = OnceLock::new();
static WASI_RUNNER_STATUS: OnceLock<Result<(), String>> = OnceLock::new();

/// How a test builds a program only to run it: with the shared runtime, where
/// the platform has one, as `hew run` does. Copying the runtime in takes
/// longer than compiling a small program. Tests of what `hew build` leaves
/// behind keep its default.
pub const LINK: &str = if cfg!(windows) {
    "--link=static"
} else {
    "--link=dynamic"
};

pub fn repo_root() -> &'static Path {
    Path::new(env!("CARGO_MANIFEST_DIR"))
        .ancestors()
        .nth(2)
        .expect("hew-cli crate should live under the repo root")
}

/// The compiler under test. Whoever asks for it is about to run it, so the
/// test waits here for its share of the machine.
pub fn hew_binary() -> PathBuf {
    hew_testutil::slots::hold_for_process();
    PathBuf::from(env!("CARGO_BIN_EXE_hew"))
}

pub fn run_wire_check(current: &str, baseline: &str) -> Output {
    let dir = tempdir();
    let current_path = dir.path().join("current.hew");
    let baseline_path = dir.path().join("baseline.hew");
    std::fs::write(&current_path, current).unwrap();
    std::fs::write(&baseline_path, baseline).unwrap();

    check_paths(&current_path, &baseline_path)
}

pub fn check_paths(current: &Path, baseline: &Path) -> Output {
    Command::new(hew_binary())
        .args(["wire", "check"])
        .arg(current)
        .arg("--against")
        .arg(baseline)
        .current_dir(repo_root())
        .output()
        .unwrap()
}

pub fn require_codegen() {
    if let Err(error) = CODEGEN_STATUS.get_or_init(bootstrap_codegen) {
        panic!("{error}");
    }
}

/// Panics when the WASI toolchain or the `wasmtime` runtime is unavailable.
///
/// There is deliberately no non-panicking variant: a skip that returns green
/// asserts nothing, and a missing runner is a provisioning failure.
///
/// A caller that genuinely wants to skip on an unsupported host must say so at
/// its own site, where the condition is visible and reviewable, rather than
/// inheriting it from a shared helper.
pub fn require_wasi_runner() {
    if let Err(error) = WASI_RUNNER_STATUS.get_or_init(bootstrap_wasi_runner) {
        panic!("{error}");
    }
}

fn bootstrap_codegen() -> Result<(), String> {
    hew_testutil::ensure_hew_lib_built().map(|_lib_path| ())
}

fn bootstrap_wasi_runner() -> Result<(), String> {
    if wasmtime::run_command().is_none() {
        return Err(
            "failed to bootstrap WASI runner prerequisites: `wasmtime` not found \
             (checked PATH and ~/.wasmtime/bin)"
                .to_string(),
        );
    }

    // Every wasm32-wasip1 staticlib is a shared-target artifact that `wasm-ld`
    // reads while a sibling nextest process could be rewriting it. The build
    // authority is the single writer; this suite only names what it needs.
    hew_testutil::ensure_wasm_runtime_built()
        .map_err(|error| format!("failed to bootstrap WASI runner runtime: {error}"))?;

    hew_testutil::ensure_wasm_std_built().map_err(|error| {
        format!("failed to bootstrap WASI stdlib archive libhew_std.a: {error}")
    })?;

    Ok(())
}

pub fn tempdir() -> tempfile::TempDir {
    tempfile::tempdir().expect("create hew-cli tempdir")
}

pub fn hew_command() -> Command {
    Command::new(hew_binary())
}

pub fn run_hew(args: &[&str]) -> Output {
    hew_command()
        .args(args)
        .stdout(std::process::Stdio::piped())
        .stderr(std::process::Stdio::piped())
        .output()
        .expect("failed to spawn hew binary")
}

/// Building an executable or a native package archive has a separate deadline
/// from running a binary, and `hew run` and `hew test` do both. A guest
/// program whose first argument happens to be "build" is still a normal run.
pub fn command_timeout(command: &Command) -> std::time::Duration {
    if command.get_program() != hew_binary() {
        return DEFAULT_EXEC_TIMEOUT;
    }
    let mut args = command.get_args().map(OsStr::to_str);
    match [
        args.next().flatten(),
        args.next().flatten(),
        args.next().flatten(),
    ] {
        [Some("build"), _, _] | [Some("pkg"), Some("native"), Some("build")] => {
            DEFAULT_COMPILE_TIMEOUT
        }
        [Some("run" | "test"), _, _] => DEFAULT_COMPILE_TIMEOUT + DEFAULT_EXEC_TIMEOUT,
        _ => DEFAULT_EXEC_TIMEOUT,
    }
}

pub fn run_bounded_command(command: Command, label: impl Into<String>) -> Output {
    let timeout = command_timeout(&command);
    try_run_bounded_command(command, label, timeout).unwrap_or_else(|error| panic!("{error}"))
}

pub fn try_run_bounded_command(
    mut command: Command,
    label: impl Into<String>,
    timeout: std::time::Duration,
) -> Result<Output, BoundedExecError> {
    hew_testutil::run_command_bounded(&mut command, label, timeout)
}

pub fn run_bounded_command_with_stdin(
    mut command: Command,
    label: impl Into<String>,
    stdin: &[u8],
) -> Output {
    let timeout = command_timeout(&command);
    hew_testutil::run_command_bounded_with_stdin(&mut command, label, timeout, stdin)
        .unwrap_or_else(|error| panic!("{error}"))
}

pub fn run_bounded_hew_run(source: &Path, current_dir: &Path) -> Output {
    let mut command = hew_command();
    command.arg("run").arg(source).current_dir(current_dir);
    run_bounded_command(command, format!("hew run {}", source.display()))
}

pub fn bounded_hew_command<I, S>(args: I, current_dir: &Path, label: impl Into<String>) -> Output
where
    I: IntoIterator<Item = S>,
    S: AsRef<OsStr>,
{
    let mut command = hew_command();
    command.args(args).current_dir(current_dir);
    run_bounded_command(command, label)
}

pub fn run_hew_in(current_dir: &Path, args: &[&str]) -> Output {
    hew_command()
        .args(args)
        .current_dir(current_dir)
        .stdout(std::process::Stdio::piped())
        .stderr(std::process::Stdio::piped())
        .output()
        .expect("failed to spawn hew binary")
}

pub fn assert_success(output: &Output, context: &str) {
    assert!(
        output.status.success(),
        "{context}\n{}",
        describe_output(output)
    );
}

pub fn describe_output(output: &Output) -> String {
    format!(
        "stdout:\n{}\nstderr:\n{}",
        String::from_utf8_lossy(&output.stdout),
        String::from_utf8_lossy(&output.stderr),
    )
}

fn tool_available(name: &str) -> bool {
    Command::new(name)
        .arg("--version")
        .output()
        .is_ok_and(|output| output.status.success())
}

pub fn strip_ansi(input: &str) -> String {
    let mut out = String::with_capacity(input.len());
    let mut chars = input.chars().peekable();
    while let Some(ch) = chars.next() {
        if ch == '\u{1b}' && chars.next_if_eq(&'[').is_some() {
            for next in chars.by_ref() {
                if ('@'..='~').contains(&next) {
                    break;
                }
            }
            continue;
        }
        out.push(ch);
    }
    out
}
