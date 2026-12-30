//! Live-debugger e2e for `hew build -g`: build a real binary, drive `lldb`
//! (or `gdb`) in batch mode to a breakpoint, and assert the locals the debugger
//! reports. This is the gate a static-IR review cannot stand in for — it proves
//! the END-TO-END story (codegen → linker → DWARF → debugger) a backend dev
//! actually experiences. It caught what the IR-level harness could not: a
//! shadowed inner `let first` whose breakpoint reported the OUTER binding's
//! value, and an `optnone`-less `-O0` body whose slot lagged its value.
//!
//! A missing debugger is a HARD FAILURE, not a skip: a skip silently passed
//! for as long as no CI runner shipped gdb/lldb, reporting success while
//! proving nothing.
//!
//! # Platform scope
//!
//! This suite is compiled and run on **Linux, macOS, and FreeBSD** — the
//! platforms where gdb/lldb consume DWARF from ELF and Mach-O objects.
//!
//! `hew build -g` emits DWARF debug info on all platforms (ELF on Linux, Mach-O
//! on macOS, PE/COFF on Windows). gdb and lldb read DWARF from ELF and Mach-O
//! reliably. On Windows the native debug-info format is CodeView/PDB; lldb-on-
//! Windows does not fully read DWARF embedded in a PE/COFF binary, so the
//! debugger-read assertions here would produce empty output and false-fail.
//!
//! The DWARF *emission* is tested cross-platform by `hew-codegen-rs`'s
//! `dwarf_emitted_object` suite (using dwarfdump/llvm-dwarfdump on the object
//! file directly) — those tests continue to run on all platforms.
//!
//! Windows-native debuggability is covered separately by the Windows PDB CI
//! check because lldb-on-Windows does not fully read DWARF-in-PE.

mod support;

// The live-debugger helpers and test only compile on the DWARF-debugger platforms
// (Linux / macOS / FreeBSD). On Windows, `hew build -g` emits DWARF into PE/COFF but
// lldb-on-Windows does not fully read DWARF-in-PE — the local reads return empty.
#[cfg(any(target_os = "linux", target_os = "macos", target_os = "freebsd"))]
use std::path::Path;
#[cfg(any(target_os = "linux", target_os = "macos", target_os = "freebsd"))]
use std::process::Command;

#[cfg(any(target_os = "linux", target_os = "macos", target_os = "freebsd"))]
use support::{hew_binary, require_codegen, tempdir, try_run_bounded_command};

#[cfg(any(target_os = "linux", target_os = "macos", target_os = "freebsd"))]
const SHADOW_SRC: &str = "\
fn probe(selector: i32) -> i32 {
    let first = selector + 1;
    {
        let first = selector + 2;
        println(first);
    }
    first
}

fn main() {
    println(probe(41))
}
";

#[cfg(any(target_os = "linux", target_os = "macos", target_os = "freebsd"))]
const AWAIT_SRC: &str = "\
actor Calculator {
    receive fn value(n: i64) -> i64 {
        n + 1
    }
}

fn main() {
    let before: i64 = 41;
    let calculator = spawn Calculator;
    let reply = calculator.value(before);
    let after = before + 1;
    println(after);
    match reply {
        .Ok(value) => println(value),
        .Err(_) => println(-1),
    }
}
";

#[cfg(any(target_os = "linux", target_os = "macos", target_os = "freebsd"))]
/// The handler parks on an explicit `sleep` before the breakpoint line: an
/// actor ask can complete inside the first activation, and then the stop is
/// reached through `dispatch` with no resume frame to name.
const HANDLER_SRC: &str = "\
actor Source {
    receive fn value() -> i64 {
        42
    }
}

actor Handler {
    let source: Source;

    receive fn run() -> i64 {
        let before: i64 = 7;
        let reply = source.value();
        sleep(10ms);
        let after = before + 1;
        println(after);
        match reply {
            .Ok(value) => value,
            .Err(_) => -1,
        }
    }
}

fn main() {
    let source = spawn Source;
    let handler = spawn Handler { source: source };
    let _ = handler.run();
}
";

/// A receive handler whose local becomes initialized after a sleep. Where the
/// runtime switches stacks, `compute` is an ordinary function whose stack parks.
#[cfg(any(target_os = "linux", target_os = "macos", target_os = "freebsd"))]
const SLEEP_SRC: &str = "\
actor Worker {
    receive fn compute(n: i64) -> i64 {
        let x: i64 = n + 1;
        sleep(10ms);
        let y: i64 = x + 34;
        println(y);
        y
    }
}

fn main() {
    let worker = spawn Worker;
    match worker.compute(7) {
        .Ok(value) => println(value),
        .Err(_) => println(-1),
    }
}
";

/// Scalar AND reference locals reassigned AFTER a suspend point. The string
/// reassignment lowers through the raii-null-after-move sequence (release the
/// prior value, null the slot, store the replacement), so an anchor that
/// blindly tracked every store would carry the interior null into the
/// debugger — `s = 0x0` on the very line a user breaks at. An honesty fixture
/// must cover the type classes where dishonesty is possible: a scalar-only
/// fixture missed exactly this.
#[cfg(any(target_os = "linux", target_os = "macos", target_os = "freebsd"))]
const SLEEP_REASSIGN_SRC: &str = "\
actor Worker {
    receive fn compute(n: i64) -> i64 {
        var k: i64 = n;
        var s: string = \"before\";
        sleep(10ms);
        k = n + 1;
        s = \"after\";
        println(s);
        println(k);
        k
    }
}

fn main() {
    let worker = spawn Worker;
    match worker.compute(7) {
        .Ok(value) => println(value),
        .Err(_) => println(-1),
    }
}
";

/// A reference local CONDITIONALLY reassigned after the suspend, on a branch
/// the run never takes (`n = 7`). Value-anchoring pays for its honesty with
/// availability here: the pre-suspend "before" range dies at the suspend, and
/// no post-suspend anchor executes, so the local reads unavailable even
/// though its value is live in the frame. That is honest-absent — acceptable
/// under A305 — and this fixture pins that it stays absent-or-correct and can
/// never silently become a wrong value. Recovering availability belongs to
/// the full-fidelity follow-on (see `emit_honest_coroutine_local_locations`).
#[cfg(any(target_os = "linux", target_os = "macos", target_os = "freebsd"))]
const SLEEP_CONDITIONAL_SRC: &str = "\
actor Worker {
    receive fn compute(n: i64) -> i64 {
        var s: string = \"before\";
        sleep(10ms);
        if n > 100 {
            s = \"high\";
        }
        println(n);
        n
    }
}

fn main() {
    let worker = spawn Worker;
    match worker.compute(7) {
        .Ok(value) => println(value),
        .Err(_) => println(-1),
    }
}
";

#[cfg(any(target_os = "linux", target_os = "macos", target_os = "freebsd"))]
const ENUM_SRC: &str = "\
type Payload {
    code: i64;
}

enum Status {
    Idle;
    Packet(Payload);
}

fn main() {
    let status = Status.Packet(Payload { code: 7 });
    println(1);
}
";

#[cfg(any(target_os = "linux", target_os = "macos", target_os = "freebsd"))]
fn workspace() -> tempfile::TempDir {
    tempdir()
}

#[cfg(any(target_os = "linux", target_os = "macos", target_os = "freebsd"))]
struct DebugFixture {
    _dir: tempfile::TempDir,
    src: std::path::PathBuf,
    binary: std::path::PathBuf,
}

#[cfg(any(target_os = "linux", target_os = "macos", target_os = "freebsd"))]
fn build_debug_fixture(slug: &str, source: &str) -> DebugFixture {
    let dir = workspace();
    let src = dir.path().join(format!("{slug}.hew"));
    std::fs::write(&src, source).expect("write source");
    let binary = hew_testutil::compiled_binary_path(dir.path(), slug);
    let build = Command::new(hew_binary())
        .args([
            "build",
            "-g",
            src.to_str().expect("source path utf8"),
            "-o",
            binary.to_str().expect("binary path utf8"),
        ])
        .output()
        .expect("run hew build -g");
    assert!(
        build.status.success(),
        "hew build -g failed:\n{}",
        String::from_utf8_lossy(&build.stderr)
    );
    assert!(binary.exists(), "binary not produced");
    warm_debug_symbols(&binary);
    DebugFixture {
        _dir: dir,
        src,
        binary,
    }
}

/// Read the fixture's debug info once before anything is measured.
///
/// A debugger indexes the whole program's debug info the first time it opens a
/// binary. Under the split-DWARF `dev` profile that means opening every
/// runtime `.dwo` file in the target directory, thousands of them; on a cold
/// cache that is I/O-bound and can take minutes - more than the deadline the
/// measured commands run under, so the
/// test would fail on the parse rather than on what it asserts. Opening and
/// quitting here pays that once, outside any measurement, and leaves every
/// later invocation answering its query in well under a second.
#[cfg(any(target_os = "linux", target_os = "macos", target_os = "freebsd"))]
fn warm_debug_symbols(binary: &Path) {
    let Some(dbg) = debugger() else {
        return;
    };
    let path = binary.to_str().expect("binary path utf8");
    let mut command = Command::new(dbg);
    if dbg == "lldb" {
        command.args(["-b", "-o", "quit", path]);
    } else {
        command.args(["--batch", "-ex", "quit", path]);
    }
    // A wedged debugger here is still a failure, just not one this fixture can
    // describe, so it gets a budget of its own rather than the measured one.
    let _ = try_run_debugger_query(
        command,
        format!("warm debug symbols for {path}"),
        std::time::Duration::from_mins(5),
    );
}

/// Wall-clock budget for a single measured gdb/lldb query, once
/// [`warm_debug_symbols`] has already paid the cold-DWARF-parse cost.
///
/// The shared harness's `DEFAULT_EXEC_TIMEOUT` (30s) was tight enough that a
/// loaded host - concurrent `make test` builds competing for CPU and I/O -
/// intermittently starved these queries past the deadline even though the
/// debugger itself was making real progress (spawn, load, `run`, hit
/// breakpoint, `print`), not hung. A generous, dedicated budget separates
/// "the debugger is slow because the machine is busy" from "the debugger is
/// stuck" the same way `warm_debug_symbols` already does for the DWARF parse.
/// `HEW_DEBUGGER_TEST_TIMEOUT_SECS` overrides it for unusually loaded hosts
/// without editing the source.
#[cfg(any(target_os = "linux", target_os = "macos", target_os = "freebsd"))]
fn debugger_query_timeout() -> std::time::Duration {
    std::env::var("HEW_DEBUGGER_TEST_TIMEOUT_SECS")
        .ok()
        .and_then(|value| value.parse::<u64>().ok())
        .map_or(std::time::Duration::from_mins(2), |secs| {
            std::time::Duration::from_secs(secs)
        })
}

#[cfg(any(target_os = "linux", target_os = "macos", target_os = "freebsd"))]
fn try_run_debugger_query(
    mut command: Command,
    label: impl Into<String>,
    timeout: std::time::Duration,
) -> Result<std::process::Output, hew_testutil::BoundedExecError> {
    if command.get_program() == "lldb" {
        // Let debugserver kill its inferior when a timeout kills LLDB.
        command.args(["-O", "settings set target.detach-on-error false"]);
    }
    try_run_bounded_command(command, label, timeout)
}

/// Run a measured gdb/lldb query under [`debugger_query_timeout`] instead of
/// the shared harness's default 30s deadline, and panic with the harness's
/// own clear timeout diagnostic (command, configured deadline, elapsed time,
/// captured output) rather than a bare assertion failure.
#[cfg(any(target_os = "linux", target_os = "macos", target_os = "freebsd"))]
fn run_debugger_query(command: Command, label: impl Into<String>) -> std::process::Output {
    try_run_debugger_query(command, label, debugger_query_timeout())
        .unwrap_or_else(|error| panic!("{error}"))
}

/// Require the platform debugger provisioned by CI.
#[cfg(any(target_os = "linux", target_os = "macos", target_os = "freebsd"))]
fn debugger() -> Option<&'static str> {
    #[cfg(any(target_os = "linux", target_os = "freebsd"))]
    let debugger = "gdb";
    #[cfg(target_os = "macos")]
    let debugger = "lldb";
    Command::new(debugger)
        .arg("--version")
        .output()
        .is_ok_and(|output| output.status.success())
        .then_some(debugger)
}

/// A missing debugger is a hard failure, not a skip. A skip here silently
/// passed for as long as no CI runner shipped gdb/lldb — reporting success
/// while proving nothing, the same failure class as debug info that prints a
/// wrong value. Every platform this suite compiles on must provide a debugger
/// (CI installs gdb on Linux and FreeBSD; macOS runners ship lldb with the
/// Xcode command-line tools).
#[cfg(any(target_os = "linux", target_os = "macos", target_os = "freebsd"))]
fn require_debugger() -> &'static str {
    debugger().unwrap_or_else(|| {
        panic!(
            "no debugger found on {}: install gdb (Linux/FreeBSD) or lldb \
             (macOS, via the Xcode command-line tools) — this live-debugger \
             proof must run, a skip would report success while proving nothing",
            std::env::consts::OS
        )
    })
}

/// Which debugger actually ran, for a failure message.
///
/// A rendering assertion that fails on one machine and passes on another is
/// usually the debugger's version rather than the DWARF. Naming the binary and
/// its version in the panic turns that into a one-line diagnosis.
#[cfg(any(target_os = "linux", target_os = "macos", target_os = "freebsd"))]
fn debugger_identity(debugger: &str) -> String {
    let first_line = |output: std::process::Output| {
        String::from_utf8_lossy(&output.stdout)
            .lines()
            .next()
            .unwrap_or_default()
            .to_owned()
    };
    let version = Command::new(debugger)
        .arg("--version")
        .output()
        .map_or_else(|error| error.to_string(), first_line);
    let path = Command::new("which")
        .arg(debugger)
        .output()
        .map_or_else(|error| error.to_string(), first_line);
    format!("{path} [{version}]")
}

#[cfg(any(target_os = "linux", target_os = "macos", target_os = "freebsd"))]
fn debugger_quote(path: &str) -> String {
    let mut quoted = String::with_capacity(path.len() + 2);
    quoted.push('"');
    for ch in path.chars() {
        match ch {
            '\\' => quoted.push_str("\\\\"),
            '"' => quoted.push_str("\\\""),
            _ => quoted.push(ch),
        }
    }
    quoted.push('"');
    quoted
}

/// Run the debugger to a breakpoint on `line` and return its stdout. Reads the
/// local `first` at that stop.
#[cfg(any(target_os = "linux", target_os = "macos", target_os = "freebsd"))]
fn read_first_at_line(debugger: &str, binary: &Path, src: &Path, line: u32) -> String {
    let src = src.to_str().expect("src path utf8");
    let quoted_src = debugger_quote(src);
    let bin = binary.to_str().expect("bin path utf8");
    let cmd = if debugger == "lldb" {
        let mut c = Command::new("lldb");
        c.args([
            "-b",
            "-o",
            &format!("breakpoint set --file {quoted_src} --line {line}"),
            "-o",
            "run",
            "-o",
            "frame variable first",
            "-o",
            "quit",
            bin,
        ]);
        c
    } else {
        let mut c = Command::new("gdb");
        c.args([
            "--batch",
            "-ex",
            &format!("break {quoted_src}:{line}"),
            "-ex",
            "run",
            "-ex",
            "print first",
            bin,
        ]);
        c
    };
    let out = run_debugger_query(cmd, format!("{debugger} @ line {line}"));
    let mut text = String::from_utf8_lossy(&out.stdout).into_owned();
    if !out.stderr.is_empty() {
        text.push_str("\n[stderr]\n");
        text.push_str(&String::from_utf8_lossy(&out.stderr));
    }
    text
}

#[cfg(any(target_os = "linux", target_os = "macos", target_os = "freebsd"))]
#[test]
fn debugger_reads_shadowed_local_by_innermost_binding() {
    require_codegen();
    let dbg = require_debugger();
    let fixture = build_debug_fixture("shadow", SHADOW_SRC);
    let (binary, src) = (&fixture.binary, &fixture.src);

    // Inner breakpoint (the `println(first)` line) must report the INNER
    // binding's value 43 (selector + 2), not the outer 42 (selector + 1).
    let inner = read_first_at_line(dbg, binary, src, 5);
    assert!(
        inner.contains("43"),
        "inner breakpoint must read the shadowed inner `first` = 43 (selector+2); \
         got:\n{inner}"
    );
    assert!(
        !inner.contains("= 42"),
        "inner breakpoint must NOT read the outer `first` = 42 (the leak bug);\n{inner}"
    );

    // Outer breakpoint (after the inner block closes) must report the OUTER
    // binding's value 42.
    let outer = read_first_at_line(dbg, binary, src, 7);
    assert!(
        outer.contains("42"),
        "outer breakpoint must read the outer `first` = 42 (selector+1); got:\n{outer}"
    );
}

/// Query the whole frame. An unavailable local outside its scope is still a
/// leak, and asking for one name can hide a second declaration of that name.
#[cfg(any(target_os = "linux", target_os = "macos", target_os = "freebsd"))]
#[test]
fn debugger_lists_only_the_current_loop_and_pattern_bindings() {
    require_codegen();
    let dbg = require_debugger();
    let fixture = build_debug_fixture(
        "binding-scopes",
        include_str!("fixtures/debug_binding_scopes.hew"),
    );
    let src = debugger_quote(fixture.src.to_str().expect("src path utf8"));
    // The same function runs twice. Both arms bind `part`, with different values.
    let stops = [
        (3, None),
        (5, Some(("index", "11"))),
        (7, None),
        (9, Some(("found", "22"))),
        (13, None),
        (16, Some(("part", "22"))),
        (20, None),
        (22, Some(("item", "22"))),
        (25, None),
        (30, Some(("kept", "22"))),
        (3, None),
        (5, Some(("index", "11"))),
        (7, None),
        (11, None),
        (13, None),
        (18, Some(("part", "33"))),
        (20, None),
        (25, None),
        (27, None),
    ];
    let mut command = Command::new(dbg);
    let (batch, execute, list, separator) = if dbg == "lldb" {
        (
            "-b",
            "-o",
            "frame variable",
            format!("script print(\"{STOP_SPLIT}\")"),
        )
    } else {
        (
            "--batch",
            "-ex",
            "info locals",
            format!("echo {STOP_SPLIT}\\n"),
        )
    };
    command.arg(batch);
    let lines: std::collections::BTreeSet<_> = stops.iter().map(|(line, _)| *line).collect();
    for line in lines {
        let breakpoint = if dbg == "lldb" {
            format!("breakpoint set --file {src} --line {line}")
        } else {
            format!("break {src}:{line}")
        };
        command.arg(execute).arg(breakpoint);
    }
    for index in 0..stops.len() {
        let resume = if index == 0 { "run" } else { "continue" };
        command.args([execute, resume, execute, &separator, execute, list]);
    }
    command.arg(&fixture.binary);
    let out = run_debugger_query(command, format!("{dbg} binding scopes"));
    let text = String::from_utf8_lossy(&out.stdout);
    assert!(
        out.status.success(),
        "{dbg} failed:\n{text}\n{}",
        String::from_utf8_lossy(&out.stderr)
    );

    // Match the marker on its own line so LLDB's command echo never splits a stop.
    let lines: Vec<_> = text.lines().collect();
    let sections: Vec<_> = lines
        .split(|line| line.trim() == STOP_SPLIT)
        .skip(1)
        .collect();
    assert_eq!(sections.len(), stops.len(), "{text}");
    for ((line, binding), section) in stops.into_iter().zip(sections) {
        let mut locals: Vec<_> = section
            .iter()
            .filter_map(|row| {
                let (left, value) = row.split_once(" = ")?;
                let name = left.split_whitespace().last()?;
                matches!(
                    name,
                    "outside" | "index" | "found" | "part" | "item" | "kept"
                )
                .then_some((name, value.trim()))
            })
            .collect();
        let mut expected = vec![("outside", "99")];
        expected.extend(binding);
        expected.sort_unstable();
        locals.sort_unstable();
        assert_eq!(locals, expected, "{dbg} locals at line {line}:\n{text}");
    }
}

#[cfg(any(target_os = "linux", target_os = "macos", target_os = "freebsd"))]
#[test]
fn debugger_hits_await_body_before_and_after_suspend_with_live_local() {
    require_codegen();
    let dbg = require_debugger();
    let fixture = build_debug_fixture("await-locals", AWAIT_SRC);
    let src = debugger_quote(fixture.src.to_str().expect("src path utf8"));
    let bin = fixture.binary.to_str().expect("bin path utf8");
    // lldb uses hardware breakpoints to avoid patching coroutine code while
    // runtime threads execute it. gdb cannot: the CI Linux runner (and every
    // Linux host probed) reports "No hardware breakpoint support in the
    // target" for `hbreak` unconditionally — the debug registers are not
    // available to gdb's ptrace path there — so the gdb branch uses software
    // breakpoints instead.
    let cmd = if dbg == "lldb" {
        let mut command = Command::new("lldb");
        command.args([
            "-b",
            "-o",
            &format!("breakpoint set -H --file {src} --line 10"),
            "-o",
            &format!("breakpoint set -H --file {src} --line 12"),
            "-o",
            "run",
            "-o",
            "frame variable before",
            // Resuming re-enters the body at the await line, so the suspend
            // breakpoint would take the continue. Disabling it lands the next
            // stop on the statement after the await.
            "-o",
            "breakpoint disable 1",
            "-o",
            "continue",
            "-o",
            "frame variable before after",
            "-o",
            "quit",
            bin,
        ]);
        command
    } else {
        let mut command = Command::new("gdb");
        command.args([
            "--batch",
            "-ex",
            &format!("break {src}:10"),
            "-ex",
            &format!("break {src}:12"),
            "-ex",
            "run",
            "-ex",
            "print before",
            // See the lldb branch: the suspend breakpoint would take the
            // continue when the coroutine resumes at the await line.
            "-ex",
            "disable 1",
            "-ex",
            "continue",
            "-ex",
            "print before",
            "-ex",
            "print after",
            bin,
        ]);
        command
    };
    let out = run_debugger_query(cmd, format!("{dbg} await pre/post suspend"));
    let text = String::from_utf8_lossy(&out.stdout);
    assert!(
        out.status.success(),
        "{dbg} failed while debugging await body:\n{text}\n{}",
        String::from_utf8_lossy(&out.stderr)
    );
    assert!(
        text.contains("before = 41") || text.contains("$1 = 41"),
        "pre-suspend breakpoint must expose `before = 41`:\n{text}"
    );
    assert!(
        text.contains("after = 42") || text.contains("$3 = 42"),
        "post-suspend breakpoint must expose `after = 42`:\n{text}"
    );
}

/// A305: a debugger stopped where a local's store has not executed must report
/// the local UNAVAILABLE — never a confidently wrong value. Before the honest
/// location pass, `y` here read as stack garbage at the pre-suspend stop and
/// at the post-suspend stop before its assignment; the declared slot genuinely
/// held the wrong bits at those PCs.
#[cfg(any(target_os = "linux", target_os = "macos", target_os = "freebsd"))]
#[test]
fn debugger_reports_unstored_post_suspend_local_unavailable_not_wrong() {
    require_codegen();
    let dbg = require_debugger();
    let fixture = build_debug_fixture("sleep-honest-locals", SLEEP_SRC);
    let src = debugger_quote(fixture.src.to_str().expect("src path utf8"));
    let bin = fixture.binary.to_str().expect("bin path utf8");
    // Stop 1 (line 4, ramp, pre-suspend): `x` stored, `y` not. Stop 2 (line 7,
    // `.resume`, post-suspend): both stored. lldb uses hardware breakpoints
    // to avoid patching coroutine code while runtime threads execute it; gdb
    // falls back to software breakpoints (see the await test above for why).
    let cmd = two_stop_sleep_cmd(dbg, &src, bin);
    let out = run_debugger_query(cmd, format!("{dbg} honest post-suspend local"));
    let text = String::from_utf8_lossy(&out.stdout);
    assert!(
        out.status.success(),
        "{dbg} failed while debugging sleep handler:\n{text}\n{}",
        String::from_utf8_lossy(&out.stderr)
    );
    let (before, after) = text.split_once(STOP_SPLIT).expect("both debugger stops");
    assert!(
        before
            .lines()
            .filter_map(debugger_n_value)
            .any(|value| value == "7"),
        "pre-suspend breakpoint must read the parameter `n = 7`:\n{text}"
    );
    let honest_n = text.lines().filter_map(debugger_n_value).all(|value| {
        value == "7" || value.contains("not available") || value.contains("optimized out")
    });
    assert!(
        after.lines().any(|line| debugger_n_value(line).is_some()) && honest_n,
        "resumed parameter must read 7 or be unavailable, never a frame pointer or stale stack value:\n{text}"
    );
    // Pre-suspend stop: the stored local reads its real value.
    assert!(
        before.contains("x = 8"),
        "pre-suspend breakpoint must read the stored `x = 8`:\n{text}"
    );
    // The unstored local must be reported absent, and must never surface a
    // fabricated numeric value at the pre-store stop. `y`'s only true value is
    // 42, and 42 may legitimately appear at the second (post-store) stop — so
    // reject any `y = <digits>` line that is not exactly 42.
    assert!(
        before.lines().any(|line| line.contains("y = ")
            && (line.contains("not available") || line.contains("optimized out"))),
        "unstored `y` must be reported unavailable/optimized-out at the pre-store stop:\n{text}"
    );
    let wrong_y = text.lines().any(|line| {
        line.split_once("y = ")
            .map(|(_, v)| v.trim())
            .is_some_and(|v| {
                v.chars()
                    .next()
                    .is_some_and(|c| c.is_ascii_digit() || c == '-')
                    && v != "42"
            })
    });
    assert!(
        !wrong_y,
        "`y` must never read as a value other than its stored 42:\n{text}"
    );
    // Post-store stop: the value is either honestly absent or the real 42 —
    // this fixture's codegen shape keeps it readable at the `y` return line.
    assert!(
        after.contains("y = 42"),
        "post-store breakpoint must read the stored `y = 42`:\n{text}"
    );
}

#[cfg(any(target_os = "linux", target_os = "macos", target_os = "freebsd"))]
fn debugger_n_value(line: &str) -> Option<&str> {
    line.strip_prefix("n = ")
        .or_else(|| line.split_once(" n = ").map(|(_, value)| value))
        .map(str::trim)
}

#[cfg(any(target_os = "linux", target_os = "macos", target_os = "freebsd"))]
fn two_stop_sleep_cmd(dbg: &str, src: &str, bin: &str) -> Command {
    if dbg == "lldb" {
        let mut command = Command::new("lldb");
        command.args([
            "-b",
            "-o",
            &format!("breakpoint set -H --file {src} --line 4"),
            "-o",
            &format!("breakpoint set -H --file {src} --line 7"),
            "-o",
            "run",
            "-o",
            "frame variable n x y",
            "-o",
            &format!("script print(\"{STOP_SPLIT}\")"),
            // The line-4 breakpoint also matches the `.resume` re-entry PC;
            // disable it so the next stop is the line-7 one.
            "-o",
            "breakpoint disable 1",
            "-o",
            "continue",
            "-o",
            "frame variable n x y",
            "-o",
            "quit",
            bin,
        ]);
        command
    } else {
        let mut command = Command::new("gdb");
        command.args([
            "--batch",
            "-ex",
            &format!("break {src}:4"),
            "-ex",
            &format!("break {src}:7"),
            "-ex",
            "run",
            // `n` is a formal parameter, which gdb lists under `info args`.
            "-ex",
            "info args",
            "-ex",
            "info locals",
            "-ex",
            &format!("echo {STOP_SPLIT}\\n"),
            "-ex",
            "disable 1",
            "-ex",
            "continue",
            "-ex",
            "info args",
            "-ex",
            "info locals",
            bin,
        ]);
        command
    }
}

/// Marker printed between the two debugger stops so each stop's reads can be
/// asserted in isolation — a single concatenated transcript cannot tell
/// "unavailable at stop 1, value at stop 2" from the reverse.
#[cfg(any(target_os = "linux", target_os = "macos", target_os = "freebsd"))]
const STOP_SPLIT: &str = "HEW_STOP_SPLIT";

/// Load the same summaries as `hew debug`; fixtures use ordinary variable
/// commands rather than a second implementation of the allocation layout.
#[cfg(any(target_os = "linux", target_os = "macos", target_os = "freebsd"))]
fn debugger_summaries(debugger: &str) -> String {
    let scripts = Path::new(env!("CARGO_MANIFEST_DIR")).join("../scripts/debug");
    if debugger == "lldb" {
        format!(
            "command script import {}",
            debugger_quote(scripts.join("hew_lldb.py").to_str().expect("script path"))
        )
    } else {
        // GDB's source command consumes the entire remainder as a path;
        // quotation marks become literal filename characters.
        format!("source {}", scripts.join("hew-gdb.py").display())
    }
}

#[cfg(any(target_os = "linux", target_os = "macos", target_os = "freebsd"))]
fn debugger_print_s(debugger: &str) -> &'static str {
    if debugger == "lldb" {
        "frame variable s"
    } else {
        "info locals"
    }
}

/// Restrict assertions to variable output, excluding source listings and
/// the inferior's own output.
#[cfg(any(target_os = "linux", target_os = "macos", target_os = "freebsd"))]
fn s_value_reads(section: &str) -> Vec<&str> {
    section
        .lines()
        .filter(|line| {
            // lldb prefixes a read with the variable's type: `(string) s = ...`.
            let line = line.trim_start();
            let line = match line.strip_prefix('(') {
                Some(typed) => typed.split_once(") ").map_or(line, |(_, rest)| rest),
                None => line,
            };
            line.starts_with("s = ")
        })
        .collect()
}

/// Whether any pointer read of `s` in this section is the value zero —
/// matched semantically (parse the hex digits) rather than against one
/// debugger's exact rendering width.
#[cfg(any(target_os = "linux", target_os = "macos", target_os = "freebsd"))]
fn s_reads_null(section: &str) -> bool {
    s_value_reads(section).iter().any(|line| {
        line.split_once("s = 0x").is_some_and(|(_, rest)| {
            let hex: String = rest.chars().take_while(char::is_ascii_hexdigit).collect();
            !hex.is_empty() && hex.chars().all(|c| c == '0')
        })
    })
}

/// Whether this section reports `s` as unavailable (lldb) / optimized out
/// (gdb), line-scoped to an `s = ` read.
#[cfg(any(target_os = "linux", target_os = "macos", target_os = "freebsd"))]
fn s_reads_unavailable(section: &str) -> bool {
    section.lines().any(|line| {
        line.contains("s = ") && (line.contains("not available") || line.contains("optimized out"))
    })
}

/// Build the two-stop debugger script for the reassignment fixture: stop at
/// line 8 and line 9, read `k` and `s` at each, with [`STOP_SPLIT`] printed
/// between the stops. lldb uses hardware breakpoints; gdb falls back to
/// software breakpoints (see the await test's comment for why).
#[cfg(any(target_os = "linux", target_os = "macos", target_os = "freebsd"))]
fn two_stop_reassign_cmd(dbg: &str, src: &str, bin: &str) -> Command {
    if dbg == "lldb" {
        let mut command = Command::new("lldb");
        command.args([
            "-b",
            "-o",
            &debugger_summaries(dbg),
            "-o",
            &format!("breakpoint set -H --file {src} --line 8"),
            "-o",
            &format!("breakpoint set -H --file {src} --line 9"),
            "-o",
            "run",
            "-o",
            "frame variable k",
            "-o",
            debugger_print_s(dbg),
            "-o",
            &format!("script print(\"{STOP_SPLIT}\")"),
            "-o",
            "breakpoint disable 1",
            "-o",
            "continue",
            "-o",
            "frame variable k",
            "-o",
            debugger_print_s(dbg),
            "-o",
            "quit",
            bin,
        ]);
        command
    } else {
        let mut command = Command::new("gdb");
        command.args([
            "--batch",
            "-ex",
            &debugger_summaries(dbg),
            "-ex",
            &format!("break {src}:8"),
            "-ex",
            &format!("break {src}:9"),
            "-ex",
            "run",
            // Scalar expressions use C syntax; ordinary local displays use
            // the shipped managed-value summaries.
            "-ex",
            "set language c",
            "-ex",
            "printf \"k = %ld\\n\", k",
            "-ex",
            debugger_print_s(dbg),
            "-ex",
            &format!("echo {STOP_SPLIT}\\n"),
            "-ex",
            "disable 1",
            "-ex",
            "continue",
            "-ex",
            "printf \"k = %ld\\n\", k",
            "-ex",
            debugger_print_s(dbg),
            bin,
        ]);
        command
    }
}

#[cfg(any(target_os = "linux", target_os = "macos", target_os = "freebsd"))]
const MANAGED_VALUES_SRC: &str = r#"fn main() {
    var s: string = "hé\0🦀";
    let empty: string = "";
    var raw: bytes = bytes.new();
    raw.push(99);
    raw.push(0);
    raw.push(255);
    raw.push(128);
    var b = raw[1..3];
    let empty_bytes = bytes.new();
    println(empty_bytes.len());
    println(1);
    sleep(1ms);
    s = "après 🧭";
    b = raw[2..4];
    println(2);
    println(s);
    println(b.len());
    println(empty);
    println(empty_bytes.len());
}
"#;

/// Ordinary debugger displays must follow the current owners across a real
/// suspension and reassignment, including embedded NUL and a bytes slice.
#[cfg(any(target_os = "linux", target_os = "macos", target_os = "freebsd"))]
#[test]
fn debugger_displays_managed_values_before_and_after_suspension() {
    require_codegen();
    let dbg = require_debugger();
    let fixture = build_debug_fixture("managed-values", MANAGED_VALUES_SRC);
    let src = debugger_quote(fixture.src.to_str().expect("source path"));
    let mut command = Command::new(dbg);
    if dbg == "lldb" {
        command.args([
            "-b",
            "-o",
            &debugger_summaries(dbg),
            "-o",
            &format!("breakpoint set --file {src} --line 12"),
            "-o",
            &format!("breakpoint set --file {src} --line 16"),
            "-o",
            "run",
            "-o",
            "frame variable s b empty empty_bytes",
            "-o",
            &format!("script print(\"{STOP_SPLIT}\")"),
            "-o",
            "breakpoint disable 1",
            "-o",
            "continue",
            "-o",
            "frame variable s b empty empty_bytes",
            "-o",
            "quit",
        ]);
    } else {
        command.args([
            "--batch",
            "-ex",
            &debugger_summaries(dbg),
            "-ex",
            &format!("break {src}:12"),
            "-ex",
            &format!("break {src}:16"),
            "-ex",
            "run",
            "-ex",
            "info locals",
            "-ex",
            &format!("echo {STOP_SPLIT}\\n"),
            "-ex",
            "disable 1",
            "-ex",
            "continue",
            "-ex",
            "info locals",
        ]);
    }
    command.arg(&fixture.binary);
    let out = run_debugger_query(command, format!("{dbg} managed value summaries"));
    let text = String::from_utf8_lossy(&out.stdout);
    assert!(
        out.status.success(),
        "{text}\n{}",
        String::from_utf8_lossy(&out.stderr)
    );
    let (before, after) = text.split_once(STOP_SPLIT).expect("both debugger stops");
    for (section, string, bytes) in [
        (before, r#""hé\u0000🦀""#, "bytes[0, 255]"),
        (after, "\"après 🧭\"", "bytes[255, 128]"),
    ] {
        assert!(
            s_value_reads(section)
                .iter()
                .any(|line| line.ends_with(string)),
            "current string missing from {}:\n{text}",
            debugger_identity(dbg)
        );
        assert!(
            section
                .lines()
                .any(|line| line.contains("b = ") && line.ends_with(bytes)),
            "current slice missing:\n{text}"
        );
        assert!(
            section
                .lines()
                .any(|line| line.contains("empty_bytes = bytes[]")),
            "empty bytes missing:\n{text}"
        );
        // LLDB renders null pointers before consulting summaries. Null is
        // the canonical empty string; GDB lets the summary spell it as "".
        let empty = if dbg == "lldb" {
            "empty = NULL"
        } else {
            "empty = \"\""
        };
        assert!(
            section.lines().any(|line| line.ends_with(empty)),
            "empty string missing:\n{text}"
        );
    }
}

#[cfg(any(target_os = "linux", target_os = "macos", target_os = "freebsd"))]
const VECTOR_ARGUMENTS_SRC: &str = r#"type Item {
    name: string;
    n: i64;
}

fn look(xs: Vec<i64>, names: Vec<string>, items: Vec<Item>, empty: Vec<f64>) -> i64 {
    for name in names {
        println(name);
    }
    xs.len() + items.len() + empty.len()
}

fn main() {
    println(look([3, 4, 5], ["ann", "bob"], [Item { name: "x", n: 1 }], []));
}
"#;

/// A breakpoint on a function stops with its arguments readable, vectors show
/// their elements, and lowering's own variables stay hidden.
#[cfg(any(target_os = "linux", target_os = "macos", target_os = "freebsd"))]
#[test]
fn breakpoint_on_a_function_shows_its_arguments_and_vector_elements() {
    require_codegen();
    let dbg = require_debugger();
    let fixture = build_debug_fixture("vector-arguments", VECTOR_ARGUMENTS_SRC);
    let src = debugger_quote(fixture.src.to_str().expect("source path"));
    let mut command = Command::new(dbg);
    let steps = if dbg == "lldb" {
        command.arg("-b");
        [
            debugger_summaries(dbg),
            "breakpoint set --name look".to_string(),
            "run".to_string(),
            "frame variable".to_string(),
            format!("breakpoint set --file {src} --line 8"),
            "continue".to_string(),
            "frame variable".to_string(),
        ]
    } else {
        command.arg("--batch");
        [
            debugger_summaries(dbg),
            "break look".to_string(),
            "run".to_string(),
            "info args".to_string(),
            format!("break {src}:8"),
            "continue".to_string(),
            "info locals".to_string(),
        ]
    };
    for step in steps {
        command
            .arg(if dbg == "lldb" { "-o" } else { "-ex" })
            .arg(step);
    }
    command.arg(&fixture.binary);
    let out = run_debugger_query(command, format!("{dbg} function arguments"));
    let text = String::from_utf8_lossy(&out.stdout);
    for expected in [
        "Vec(3) = {3, 4, 5}",
        r#"Vec(2) = {"ann", "bob"}"#,
        "Vec(1) = {{",
        "Vec(0)",
    ] {
        let expected = if dbg == "lldb" {
            expected.replace(" = {", " {")
        } else {
            expected.to_string()
        };
        assert!(
            text.contains(&expected),
            "`{expected}` missing from {}:\n{text}",
            debugger_identity(dbg)
        );
    }
    assert!(
        text.lines()
            .any(|line| line.contains("name = ") && line.ends_with("\"ann\"")),
        "the loop variable is missing:\n{text}"
    );
    assert!(
        !text.contains("__hew_"),
        "a variable the source never declared is shown:\n{text}"
    );
}

/// A305, reference/type-class coverage: a string local reassigned after a
/// suspend point must never read as the raii-null-after-move interior null
/// (`s = 0x0`) — it reports unavailable until the replacement value's range
/// begins, then the real value. The reassigned scalar must only ever read its
/// true post-assignment value or unavailable.
#[cfg(any(target_os = "linux", target_os = "macos", target_os = "freebsd"))]
#[test]
fn debugger_never_reads_reassigned_reference_local_as_interior_null() {
    require_codegen();
    let dbg = require_debugger();
    let fixture = build_debug_fixture("sleep-reassign-locals", SLEEP_REASSIGN_SRC);
    let src = debugger_quote(fixture.src.to_str().expect("src path utf8"));
    let bin = fixture.binary.to_str().expect("bin path utf8");
    // Stop 1: `println(s)` (line 8), immediately after both reassignments.
    // Stop 2: `println(k)` (line 9), where `s`'s replacement range has begun.
    let cmd = two_stop_reassign_cmd(dbg, &src, bin);
    let out = run_debugger_query(cmd, format!("{dbg} reassigned reference local"));
    let text = String::from_utf8_lossy(&out.stdout);
    assert!(
        out.status.success(),
        "{dbg} failed while debugging reassignment handler:\n{text}\n{}",
        String::from_utf8_lossy(&out.stderr)
    );
    let (stop1, stop2) = text
        .split_once(STOP_SPLIT)
        .unwrap_or_else(|| panic!("transcript is missing the stop marker:\n{text}"));

    for (label, section) in [("stop 1", stop1), ("stop 2", stop2)] {
        // The interior null must never be presented as `s`'s value, at
        // either stop, matched semantically (any all-zero hex render).
        assert!(
            !s_reads_null(section),
            "`s` must never read as the raii interior null at {label}:\n{text}"
        );
        // The released pre-suspend value shown after the reassignment line
        // would equally be a lie.
        assert!(
            !s_value_reads(section)
                .iter()
                .any(|line| line.trim_end().ends_with("\"before\"")),
            "`s` must never read the released pre-suspend \"before\" at {label}:\n{text}"
        );
        // The reassigned scalar reads its true value at both stops — never
        // any other number.
        let wrong_k = section.lines().any(|line| {
            line.split_once("k = ")
                .map(|(_, v)| v.trim())
                .is_some_and(|v| {
                    v.chars()
                        .next()
                        .is_some_and(|c| c.is_ascii_digit() || c == '-')
                        && v != "8"
                })
        });
        assert!(
            !wrong_k,
            "`k` must never read as a value other than its stored 8 at {label}:\n{text}"
        );
        assert!(
            section.contains("k = 8"),
            "reassigned `k` must read 8 at {label}:\n{text}"
        );
    }

    // Stop 1 sits on the reassignment's own line: whether the replacement
    // range has begun at that PC is machine-dependent, so the honest states
    // are exactly "unavailable" or the real replacement — each matched in its
    // specific line-scoped form, never satisfiable by stdout or the listing.
    let stop1_after = s_value_reads(stop1)
        .iter()
        .any(|line| line.trim_end().ends_with("\"after\""));
    assert!(
        s_reads_unavailable(stop1) || stop1_after,
        "`s` must be unavailable or the real replacement at stop 1:\n{text}"
    );
    // By stop 2 (the next statement) the replacement range HAS begun: the
    // read must be the real value, not absence.
    assert!(
        s_value_reads(stop2)
            .iter()
            .any(|line| line.trim_end().ends_with("\"after\"")),
        "`s` must read the replacement string at stop 2:\n{text}"
    );
}

/// A305, conditional-reassignment coverage: with the reassigning branch NOT
/// taken, the local reads unavailable (the honest cost of value-anchoring —
/// its pre-suspend range died at the suspend) or, should a future change
/// recover availability, its true untouched value. It must never read the
/// branch's never-stored value, an interior null, or any other fabrication.
#[cfg(any(target_os = "linux", target_os = "macos", target_os = "freebsd"))]
#[test]
fn debugger_reports_untaken_conditional_reassignment_unavailable_not_wrong() {
    require_codegen();
    let dbg = require_debugger();
    let fixture = build_debug_fixture("sleep-conditional-locals", SLEEP_CONDITIONAL_SRC);
    let src = debugger_quote(fixture.src.to_str().expect("src path utf8"));
    let bin = fixture.binary.to_str().expect("bin path utf8");
    // One stop at `println(n)` (line 8), reached via the untaken branch.
    // lldb uses hardware breakpoints; gdb falls back to software breakpoints
    // (see the await test's comment for why).
    let cmd = if dbg == "lldb" {
        let mut command = Command::new("lldb");
        command.args([
            "-b",
            "-o",
            &debugger_summaries(dbg),
            "-o",
            &format!("breakpoint set -H --file {src} --line 8"),
            "-o",
            "run",
            "-o",
            "frame variable n",
            "-o",
            debugger_print_s(dbg),
            "-o",
            "quit",
            bin,
        ]);
        command
    } else {
        let mut command = Command::new("gdb");
        command.args([
            "--batch",
            "-ex",
            &debugger_summaries(dbg),
            "-ex",
            &format!("break {src}:8"),
            "-ex",
            "run",
            // Use the same scalar language and managed string summary as
            // the two-stop reassignment fixture.
            "-ex",
            "set language c",
            "-ex",
            "info args",
            "-ex",
            debugger_print_s(dbg),
            bin,
        ]);
        command
    };
    let out = run_debugger_query(cmd, format!("{dbg} untaken conditional reassignment"));
    let stdout = String::from_utf8_lossy(&out.stdout);
    let stderr = String::from_utf8_lossy(&out.stderr);
    assert!(
        out.status.success(),
        "{dbg} failed while debugging conditional handler:\n{stdout}\n{stderr}"
    );
    let text = stdout;
    // The never-executed branch's value must not be presented; pointer-render
    // scoped so the source listing's `s = \"high\"` line cannot trip it.
    assert!(
        !s_value_reads(&text)
            .iter()
            .any(|line| line.contains("high")),
        "`s` must never read the never-stored branch value \"high\":\n{text}"
    );
    assert!(
        !s_reads_null(&text),
        "`s` must never read as an interior null:\n{text}"
    );
    // The two honest states: unavailable (today's behaviour — the anchor
    // range died at the suspend), or the true untouched \"before\" if a
    // future full-fidelity pass recovers availability.
    let s_reads_before = s_value_reads(&text)
        .iter()
        .any(|line| line.trim_end().ends_with("\"before\""));
    assert!(
        s_reads_unavailable(&text) || s_reads_before,
        "`s` must read unavailable (or its true untouched value):\n{text}"
    );
}

#[cfg(any(target_os = "linux", target_os = "macos", target_os = "freebsd"))]
#[test]
fn debugger_names_suspended_actor_handler_frame_at_runtime_boundary() {
    require_codegen();
    let dbg = require_debugger();
    let fixture = build_debug_fixture("handler-backtrace", HANDLER_SRC);
    let src = debugger_quote(fixture.src.to_str().expect("src path utf8"));
    let bin = fixture.binary.to_str().expect("bin path utf8");
    // lldb uses hardware breakpoints; gdb falls back to software breakpoints
    // (see the await test's comment for why).
    let cmd = if dbg == "lldb" {
        let mut command = Command::new("lldb");
        command.args([
            "-b",
            "-o",
            &format!("breakpoint set -H --file {src} --line 14"),
            "-o",
            "run",
            "-o",
            "bt",
            "-o",
            "quit",
            bin,
        ]);
        command
    } else {
        let mut command = Command::new("gdb");
        command.args([
            "--batch",
            "-ex",
            &format!("break {src}:14"),
            "-ex",
            "run",
            "-ex",
            "backtrace",
            bin,
        ]);
        command
    };
    let out = run_debugger_query(cmd, format!("{dbg} handler backtrace"));
    let text = String::from_utf8_lossy(&out.stdout);
    let test_exe = std::env::current_exe().expect("test executable path");
    let profile = test_exe
        .parent()
        .and_then(Path::parent)
        .and_then(Path::file_name);
    if profile == Some(std::ffi::OsStr::new("debugger")) {
        assert!(
            !String::from_utf8_lossy(&out.stderr).contains("Could not find DWO"),
            "the full-debug runtime must have self-contained symbols:\n{}",
            String::from_utf8_lossy(&out.stderr)
        );
    }
    assert!(
        out.status.success(),
        "{dbg} failed while reading handler backtrace:\n{text}\n{}",
        String::from_utf8_lossy(&out.stderr)
    );
    // A coroutine handler is emitted as `__hew_actor_<n>_<Actor>__<fn>`, and
    // an ordinary one, whose turn parked its stack at the ask and the sleep,
    // carries its source name. The actor index is a module-local allocation,
    // so the assertion names the handler, not the index.
    assert!(
        text.contains("Handler__run") || text.contains("Handler.run"),
        "backtrace must name the Hew handler frame:\n{text}"
    );
    // Below the handler is the runtime that resumed it: a coroutine resume,
    // or the activation whose pooled stack the resumed turn runs on.
    assert!(
        text.contains("coro_resume")
            || text.contains("hew_cont_resume")
            || text.contains("coro_exec::resume_park")
            || text.contains("activate_queued_actor"),
        "backtrace must show the honest transition into the runtime that \
         resumed the handler:\n{text}"
    );
}

/// An enum is a tagged struct every debugger reads without a script: `tag`
/// names the active variant and `payload` holds it, its record fields named.
#[cfg(any(target_os = "linux", target_os = "macos", target_os = "freebsd"))]
#[test]
fn debugger_renders_enum_tag_and_payload() {
    require_codegen();
    let dbg = require_debugger();
    let fixture = build_debug_fixture("enum-render", ENUM_SRC);
    let src = debugger_quote(fixture.src.to_str().expect("src path utf8"));
    let bin = fixture.binary.to_str().expect("bin path utf8");
    let cmd = if dbg == "lldb" {
        let mut command = Command::new("lldb");
        command.args([
            "-b",
            "-o",
            &format!("breakpoint set --file {src} --line 12"),
            "-o",
            "run",
            // lldb's default `target.max-children-depth` varies by release,
            // and without an explicit --depth the nested Payload record inside
            // the variant renders as an elided `{...}` instead of
            // `(code = 7)`. Forcing a depth deep enough for this fixture's
            // nesting (Status -> payload -> Packet -> _0 -> code) makes the
            // rendering version-stable.
            "-o",
            "frame variable status --depth 10",
            "-o",
            "quit",
            bin,
        ]);
        command
    } else {
        let mut command = Command::new("gdb");
        command.args([
            "--batch",
            "-ex",
            &format!("break {src}:12"),
            "-ex",
            "run",
            "-ex",
            "print status",
            bin,
        ]);
        command
    };
    let out = run_debugger_query(cmd, format!("{dbg} enum rendering"));
    let text = String::from_utf8_lossy(&out.stdout);
    assert!(
        out.status.success(),
        "{dbg} failed while rendering enum:\n{text}\n{}",
        String::from_utf8_lossy(&out.stderr)
    );
    let identity = debugger_identity(dbg);
    assert!(
        text.contains("tag = Packet") && text.contains("code = 7"),
        "debugger must name the active variant and its payload (ran {identity}):\n{text}"
    );
}

/// A program that never reaches its breakpoint spins forever before it, so
/// `run` never returns control to the batch script. This is the negative
/// control for [`run_debugger_query`]'s generous, host-load-tolerant budget:
/// a genuine hang must still fail, and fail with a clear diagnostic, rather
/// than being mistaken for slow-but-progressing debugger work.
#[cfg(any(target_os = "linux", target_os = "macos", target_os = "freebsd"))]
const NEVER_REACHED_SRC: &str = "\
fn main() {
    var n: i64 = 0;
    loop {
        n = n + 1;
    }
    println(n);
}
";

#[cfg(any(target_os = "linux", target_os = "macos", target_os = "freebsd"))]
#[test]
fn debugger_hang_before_breakpoint_times_out_with_clear_diagnostic() {
    require_codegen();
    let dbg = require_debugger();
    let fixture = build_debug_fixture("never-reached", NEVER_REACHED_SRC);
    let src = debugger_quote(fixture.src.to_str().expect("src path utf8"));
    let bin = fixture.binary.to_str().expect("bin path utf8");

    // Break on a line the infinite loop never reaches, so `run` blocks
    // forever instead of stopping. A short, explicit deadline here (not the
    // generous `debugger_query_timeout`) keeps this control fast to run.
    let command = if dbg == "lldb" {
        let mut command = Command::new("lldb");
        command.args([
            "-b",
            "-o",
            &format!("breakpoint set --file {src} --line 6"),
            "-o",
            "run",
            "-o",
            "quit",
            bin,
        ]);
        command
    } else {
        let mut command = Command::new("gdb");
        command.args([
            "--batch",
            "-ex",
            &format!("break {src}:6"),
            "-ex",
            "run",
            bin,
        ]);
        command
    };

    let result = try_run_debugger_query(
        command,
        format!("{dbg} hang-before-breakpoint control"),
        std::time::Duration::from_secs(3),
    );
    let error = result.expect_err(
        "a program that never reaches its breakpoint must time out, not report success",
    );
    assert!(
        error.is_timeout(),
        "the hang control must fail as a timeout, not another kind of error: {error}"
    );
    let message = error.to_string();
    assert!(
        message.contains("wall-clock deadline") && message.contains("process tree was killed"),
        "timeout diagnostic must name the deadline and confirm cleanup: {message}"
    );
}

#[cfg(target_os = "linux")]
#[test]
fn hew_debug_stops_at_the_failure_raise() {
    require_codegen();
    require_debugger();
    let dir = workspace();
    let src = dir.path().join("failure.hew");
    std::fs::write(&src, "fn main() { panic(\"boom\"); }\n").expect("write source");
    let mut command = Command::new(hew_binary());
    command.arg("debug").arg(&src);
    let output = hew_testutil::run_command_bounded_with_stdin(
        &mut command,
        "hew debug stops at failure",
        std::time::Duration::from_mins(5),
        b"run\nquit\ny\n",
    )
    .expect("run hew debug under gdb");
    let stdout = String::from_utf8_lossy(&output.stdout);
    assert!(
        stdout
            .lines()
            .any(|line| line.contains("Breakpoint 1,") && line.contains("hew_fault_raise")),
        "debugger did not stop at the raise:\n{stdout}\n{}",
        String::from_utf8_lossy(&output.stderr)
    );
}

#[cfg(target_os = "linux")]
#[test]
fn hew_debug_stops_at_an_admission_failure() {
    require_codegen();
    require_debugger();
    let dir = workspace();
    let src = dir.path().join("admission.hew");
    std::fs::write(
        &src,
        include_str!("../../tests/core-acceptance/cases/actor-owned-budget-mailbox.hew"),
    )
    .expect("write source");
    let mut command = Command::new(hew_binary());
    command.arg("debug").arg(&src);
    let output = hew_testutil::run_command_bounded_with_stdin(
        &mut command,
        "hew debug stops at admission failure",
        std::time::Duration::from_mins(5),
        b"run\nquit\ny\n",
    )
    .expect("run hew debug under gdb");
    let stdout = String::from_utf8_lossy(&output.stdout);
    assert!(
        stdout
            .lines()
            .any(|line| line.contains("Breakpoint 1,") && line.contains("hew_fault_raise")),
        "debugger did not stop at the admission failure:\n{stdout}\n{}",
        String::from_utf8_lossy(&output.stderr)
    );
}

#[cfg(target_os = "linux")]
#[test]
fn debug_config_keeps_a_runnable_program_for_an_editor() {
    require_codegen();
    let dir = workspace();
    let src = dir.path().join("config.hew");
    std::fs::write(&src, "fn main() { println(42); }\n").expect("write source");
    let mut command = Command::new(hew_binary());
    command
        .current_dir(dir.path())
        .args(["debug", "--print-config"]);
    command.arg(&src).args(["--", "argument"]);
    let output = try_run_bounded_command(
        command,
        "build editor debug config",
        std::time::Duration::from_mins(5),
    )
    .expect("run hew debug --print-config");
    assert!(
        output.status.success(),
        "{}",
        String::from_utf8_lossy(&output.stderr)
    );
    let config: serde_json::Value =
        serde_json::from_slice(&output.stdout).expect("JSON configuration");
    let program = config["program"].as_str().expect("program path");
    assert_eq!(config["type"], "cppdbg");
    assert_eq!(config["args"][0], "argument");
    let setup: Vec<_> = config["setupCommands"]
        .as_array()
        .expect("setup commands")
        .iter()
        .map(|command| command["text"].as_str().expect("a command"))
        .collect();
    let mut gdb = Command::new("gdb");
    gdb.args(["-q", "-nx", "--interpreter=mi2"]);
    let commands = format!(
        "{}\n-file-exec-and-symbols {program}\n-break-list\n-gdb-exit\n",
        setup.join("\n")
    );
    let output = hew_testutil::run_command_bounded_with_stdin(
        &mut gdb,
        "gdb with the editor's setup commands",
        std::time::Duration::from_mins(5),
        commands.as_bytes(),
    )
    .expect("run gdb");
    let transcript = String::from_utf8_lossy(&output.stdout);
    assert!(!transcript.contains("^error"), "{transcript}");
    assert!(transcript.contains("Hew: hew-actors"), "{transcript}");
    let breakpoints = transcript
        .lines()
        .find(|line| line.contains("BreakpointTable"))
        .expect("a breakpoint list");
    assert!(
        breakpoints.contains("hew_fault_raise") && !breakpoints.contains("<PENDING>"),
        "{breakpoints}"
    );
    let run = Command::new(program)
        .output()
        .expect("launch retained executable");
    assert!(
        run.status.success(),
        "{}",
        String::from_utf8_lossy(&run.stderr)
    );
    assert_eq!(run.stdout, b"42\n");
}

#[cfg(target_os = "linux")]
#[test]
fn hew_debug_attaches_and_stops_at_a_failure() {
    use std::io::BufRead as _;
    use std::process::Stdio;

    require_codegen();
    require_debugger();
    let dir = workspace();
    let source = dir.path().join("attach.c");
    let binary = dir.path().join("attach-target");
    std::fs::write(
        &source,
        r#"
#include <errno.h>
#include <sched.h>
#include <stdio.h>
#include <sys/prctl.h>
volatile int proceed = 0;
__attribute__((noinline)) void hew_fault_raise(void) { __asm__ volatile(""); }
int main(void) {
    /* EINVAL: a kernel without Yama, which lets a user trace its own process. */
    if (prctl(PR_SET_PTRACER, PR_SET_PTRACER_ANY) != 0 && errno != EINVAL) return 2;
    puts("ready"); fflush(stdout);
    while (!proceed) sched_yield();
    hew_fault_raise();
    return 0;
}
"#,
    )
    .expect("write attach target");
    let output = Command::new("cc")
        .args(["-g", "-O0"])
        .arg(&source)
        .arg("-o")
        .arg(&binary)
        .output()
        .expect("compile attach target");
    assert!(
        output.status.success(),
        "{}",
        String::from_utf8_lossy(&output.stderr)
    );
    let mut target = Command::new(binary)
        .stdout(Stdio::piped())
        .spawn()
        .expect("start attach target");
    let mut ready = String::new();
    let read =
        std::io::BufReader::new(target.stdout.take().expect("target stdout")).read_line(&mut ready);
    if read.is_err() || ready.trim() != "ready" {
        let _ = target.kill();
        let _ = target.wait();
        panic!("attach target did not become ready: {read:?}, {ready:?}");
    }
    let mut command = Command::new(hew_binary());
    command.args(["debug", "attach", &target.id().to_string()]);
    let output = hew_testutil::run_command_bounded_with_stdin(
        &mut command,
        "hew debug attach",
        std::time::Duration::from_mins(5),
        b"set variable proceed = 1\ncontinue\nquit\ny\n",
    );
    let _ = target.kill();
    let _ = target.wait();
    let output = output.expect("run debugger attach");
    let stdout = String::from_utf8_lossy(&output.stdout);
    assert!(
        stdout
            .lines()
            .any(|line| line.contains("Breakpoint 1,") && line.contains("hew_fault_raise")),
        "debugger did not stop at the attached process's failure:\n{stdout}\n{}",
        String::from_utf8_lossy(&output.stderr)
    );
}

/// Capture what Hew tells the user and hands to each debugger, without
/// requiring permission to trace the target or parsing debugger output.
#[cfg(any(target_os = "linux", target_os = "macos", target_os = "freebsd"))]
fn recording_debugger(dir: &Path, name: &str) -> Command {
    use std::os::unix::fs::PermissionsExt;

    let tools = dir.join(name);
    std::fs::create_dir_all(&tools).unwrap();
    let script = tools.join(name);
    std::fs::write(
        &script,
        "#!/bin/sh\nprintf 'debugger argv: %s\\n' \"$@\" >&2\n",
    )
    .unwrap();
    std::fs::set_permissions(script, std::fs::Permissions::from_mode(0o755)).unwrap();
    let mut command = Command::new(hew_binary());
    command.env("PATH", tools);
    command
}

#[cfg(any(target_os = "linux", target_os = "macos", target_os = "freebsd"))]
fn attach_transcript(dir: &Path, binary: &Path, debugger: &str) -> String {
    let mut child = Command::new(binary)
        .stdin(std::process::Stdio::piped())
        .spawn()
        .expect("start target waiting on stdin");
    let pid = child.id();
    let result = recording_debugger(dir, debugger)
        .args(["debug", "attach", &pid.to_string()])
        .output();
    let _ = child.kill();
    child.wait().expect("reap attach target");
    let output = result.expect("run hew debug attach");
    let stderr = String::from_utf8(output.stderr).unwrap();
    let attach = if debugger == "gdb" {
        format!("attach {pid}")
    } else {
        format!("process attach --pid {pid}")
    };
    assert!(
        output.status.success() && stderr.contains(&format!("debugger argv: {attach}")),
        "{stderr}"
    );
    stderr
}

#[cfg(any(target_os = "linux", target_os = "macos", target_os = "freebsd"))]
#[test]
fn attach_explains_missing_debug_info_and_keeps_resolvable_breakpoints() {
    require_codegen();
    let dir = workspace();
    let source = dir.path().join("listen.hew");
    std::fs::write(&source, "import std.io;\nfn main() { let _ = io.read_line().expect(\"stdin\"); panic(\"boom\"); }\n").unwrap();
    for (name, options, debug, breakpoint) in [
        ("release", &[][..], false, cfg!(target_os = "macos")),
        ("debug", &["-g"][..], true, true),
        #[cfg(any(target_os = "macos", target_os = "freebsd", target_env = "gnu"))]
        ("shared", &["--link=dynamic"][..], false, true),
    ] {
        let binary = dir.path().join(name);
        let output = Command::new(hew_binary())
            .arg("build")
            .args(options)
            .arg(&source)
            .arg("-o")
            .arg(&binary)
            .output()
            .unwrap();
        assert!(
            output.status.success(),
            "{}",
            String::from_utf8_lossy(&output.stderr)
        );
        for debugger in ["gdb", "lldb"] {
            let stderr = attach_transcript(dir.path(), &binary, debugger);
            let (before, args) = stderr.split_once("debugger argv:").unwrap();
            assert_eq!(before.contains("no debug information"), !debug, "{stderr}");
            assert_eq!(args.contains("hew_fault_raise"), breakpoint, "{stderr}");
            if debug {
                assert!(!before.contains("hew build -g"), "{stderr}");
            } else {
                assert!(
                    before.contains("hew build -g")
                        && before.contains("listen.hew")
                        && before
                            .contains(&format!(" -o {}", binary.canonicalize().unwrap().display()))
                        && before.contains("registers"),
                    "{stderr}"
                );
            }
        }
    }
}

#[cfg(target_os = "macos")]
#[test]
fn attach_follows_macho_debug_map_while_the_object_exists() {
    let dir = workspace();
    let source = dir.path().join("target.c");
    let object = dir.path().join("target.o");
    let binary = dir.path().join("app");
    std::fs::write(
        &source,
        "#include <stdio.h>\nint main(void) { return getchar(); }\n",
    )
    .unwrap();
    assert!(Command::new("cc")
        .args(["-g", "-c"])
        .arg(&source)
        .arg("-o")
        .arg(&object)
        .status()
        .unwrap()
        .success());
    assert!(Command::new("cc")
        .arg(&object)
        .arg("-o")
        .arg(&binary)
        .status()
        .unwrap()
        .success());
    let stderr = attach_transcript(dir.path(), &binary, "lldb");
    assert!(
        !stderr.contains("no debug information") && !stderr.contains("hew_fault_raise"),
        "{stderr}"
    );
    std::fs::remove_file(object).unwrap();
    let stderr = attach_transcript(dir.path(), &binary, "lldb");
    assert!(
        stderr.contains("no debug information") && !stderr.contains("hew_fault_raise"),
        "{stderr}"
    );
}

#[cfg(any(target_os = "linux", target_os = "macos", target_os = "freebsd"))]
#[test]
fn debug_launch_builds_with_symbols_and_passes_program_arguments() {
    require_codegen();
    let dir = workspace();
    let source = dir.path().join("launch.hew");
    std::fs::write(&source, "fn main() { panic(\"boom\"); }\n").unwrap();
    // Keep the compiler and linker on PATH behind the recording debugger.
    let path = std::env::var_os("PATH").unwrap();
    let tools = std::iter::once(dir.path().join("gdb")).chain(std::env::split_paths(&path));
    let output = recording_debugger(dir.path(), "gdb")
        .env("PATH", std::env::join_paths(tools).unwrap())
        .arg("debug")
        .arg(&source)
        .args(["--", "two words"])
        .output()
        .unwrap();
    let stderr = String::from_utf8(output.stderr).unwrap();
    assert!(output.status.success(), "{stderr}");
    assert!(!stderr.contains("no debug information"), "{stderr}");
    assert!(
        stderr.contains("debugger argv: break hew_fault_raise"),
        "{stderr}"
    );
    assert!(stderr.contains("debugger argv: two words"), "{stderr}");
}

/// Use the actual Hew command and its automatic script discovery. Resolving
/// locations in a loaded image needs no permission to start an inferior.
#[cfg(all(target_os = "macos", debug_assertions))]
#[test]
fn hew_debug_resolves_qualified_breakpoints_in_the_loaded_program() {
    require_codegen();
    let dir = tempfile::Builder::new()
        .prefix("night shift ")
        .tempdir()
        .unwrap();
    std::fs::write(
        dir.path().join("rates.hew"),
        "pub fn toll(n: i64) -> i64 {\n    n + 1\n}\n",
    )
    .unwrap();
    std::fs::write(dir.path().join("main.hew"), "import rates;\nactor Desk {\n    receive fn charge(n: i64) -> i64 {\n        return rates.toll(n);\n    }\n}\nfn main() { let desk = spawn Desk; println(desk.charge(5).expect(\"bill\")); stop(desk); }\n").unwrap();
    let mut command = Command::new(hew_binary());
    command.current_dir(dir.path()).args(["debug", "main.hew"]);
    let output = hew_testutil::run_command_bounded_with_stdin(
        &mut command,
        "Hew source breakpoints",
        debugger_query_timeout(),
        b"hew-break rates.toll\nhew-break Desk.charge\nhew-break-receive Desk charge\nquit\n",
    )
    .unwrap();
    let text = support::describe_output(&output);
    assert!(output.status.success(), "{text}");
    assert!(text.contains("rates.toll at rates.hew:"), "{text}");
    assert_eq!(
        text.matches("Desk.charge at main.hew:").count(),
        2,
        "{text}"
    );
}

#[cfg(target_os = "macos")]
#[test]
fn pasted_lldb_source_map_finds_a_remapped_source_with_spaces() {
    require_codegen();
    let dir = tempfile::Builder::new()
        .prefix("port office ")
        .tempdir()
        .unwrap();
    let source = dir.path().join("fees.hew");
    std::fs::write(&source, "fn main() {\n    println(907);\n}\n").unwrap();
    let build = Command::new(hew_binary())
        .current_dir(dir.path())
        .args([
            "build",
            "-g",
            "fees.hew",
            "-o",
            "fees",
            "--remap-path-prefix",
        ])
        .arg(format!(
            "{}=/virtual port",
            dir.path().canonicalize().unwrap().display()
        ))
        .output()
        .unwrap();
    let text = support::describe_output(&build);
    assert!(build.status.success(), "{text}");
    let command = text
        .lines()
        .find_map(|line| line.split_once("lldb: ")?.1.strip_suffix(')'))
        .unwrap_or_else(|| panic!("{text}"));
    let mut debugger = Command::new("lldb");
    debugger.arg(dir.path().join("fees")).args([
        "--batch",
        "-o",
        command,
        "-o",
        "source list -f fees.hew -l 2",
    ]);
    let result = run_debugger_query(debugger, "paste the source map");
    assert!(
        result.status.success(),
        "{}",
        support::describe_output(&result)
    );
    assert!(
        String::from_utf8_lossy(&result.stdout).contains("907"),
        "{}",
        support::describe_output(&result)
    );
}
