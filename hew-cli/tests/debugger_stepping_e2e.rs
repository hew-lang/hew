//! Drives gdb (Linux, FreeBSD) or lldb (macOS) through a `hew build -g`
//! program and checks where it stops and which names it knows there.
//!
//! Windows debug information is `CodeView`, which has its own checks.
#![cfg(any(target_os = "linux", target_os = "macos", target_os = "freebsd"))]

mod support;

use std::process::Command;
use std::time::Duration;

use support::{hew_binary, repo_root, tempdir, try_run_bounded_command};

const DEBUGGER: &str = if cfg!(target_os = "macos") {
    "lldb"
} else {
    "gdb"
};

/// Opening a program indexes the runtime's debug information, which can take
/// minutes on a cold cache.
const BUDGET: Duration = Duration::from_mins(5);

const PROGRAM: &str = r#"actor Ledger {
    var total: i64 = 0;
    var names: Vec<string> = Vec.new();

    receive fn record(name: string, amount: i64) -> i64 {
        let before = total;
        total += amount;
        names.push(name);
        sleep(1ms);
        let settled = total - before;
        settled + before
    }
}

fn apply(f: fn(i64) -> i64, n: i64) -> i64 {
    f(n)
}

gen fn tens(limit: i64) -> i64 {
    var i: i64 = 0;
    while i < limit {
        let shown = i * 10;
        yield shown;
        i += 1;
    }
}

fn main() {
    let ledger = spawn Ledger;
    let first = ledger.record("tea", 3);
    let second = ledger.record("milk", 4);
    let base = 100;
    let shift = |n: i64| -> i64 {
        let moved = n + base;
        moved
    };
    println(apply(shift, 5));
    println(f"{first:?} {second:?}");
    for ten in tens(2) {
        println(ten);
    }
}
"#;

/// The 1-based line of the first line of `PROGRAM` that contains `text`.
fn line_of(text: &str) -> usize {
    1 + PROGRAM
        .lines()
        .position(|line| line.contains(text))
        .unwrap_or_else(|| panic!("the program has no line with `{text}`"))
}

/// One debugger session over the program, stopped at the first line that
/// contains `stop`. `WHERE` in `commands` prints the innermost frame, `LOCALS`
/// its variables, and `NEXT` steps over a line.
fn session(stop: &str, commands: &[&str]) -> String {
    let line = line_of(stop);
    let stop = if DEBUGGER == "gdb" {
        format!("break ledger.hew:{line}")
    } else {
        format!("breakpoint set --file ledger.hew --line {line}")
    };
    session_with(&["-g"], &stop, commands)
}

/// As [`session`], for a test that fails when the debugger loses a step.
fn stepping_session(stop: &str, commands: &[&str]) -> String {
    // gdb on FreeBSD can lose a step when a thread starts during it. The helper
    // has a `next` that doesn't.
    let helper = format!(
        "source {}",
        repo_root().join("scripts/debug/hew-gdb.py").display()
    );
    let helper = cfg!(target_os = "freebsd").then_some(helper.as_str());
    let commands: Vec<&str> = helper.into_iter().chain(commands.iter().copied()).collect();
    session(stop, &commands)
}

/// As [`session`], for a program built with `flags`, stopped by a debugger
/// command of its own.
fn session_with(flags: &[&str], stop: &str, commands: &[&str]) -> String {
    let dir = tempdir();
    let source = dir.path().join("ledger.hew");
    std::fs::write(&source, PROGRAM).expect("write the program");
    let program = hew_testutil::compiled_binary_path(dir.path(), "ledger");
    let build = Command::new(hew_binary())
        .arg("build")
        .args(flags)
        .arg(&source)
        .arg("-o")
        .arg(&program)
        .output()
        .expect("run hew build -g");
    assert!(
        build.status.success(),
        "hew build -g failed:\n{}",
        String::from_utf8_lossy(&build.stderr)
    );

    let gdb = DEBUGGER == "gdb";
    let mut debugger = Command::new(DEBUGGER);
    debugger.args(if gdb {
        ["-q", "-batch", "-nx"].as_slice()
    } else {
        ["-b", "-O", "settings set target.detach-on-error false"].as_slice()
    });
    let mut run = |command: &str| {
        debugger.args([if gdb { "-ex" } else { "-o" }, command]);
    };
    run(stop);
    run("run");
    for command in commands {
        run(match (*command, gdb) {
            ("WHERE", true) => "frame",
            ("WHERE", false) => "frame info",
            ("LOCALS", true) => "info locals",
            ("LOCALS", false) => "frame variable",
            ("NEXT", _) => "next",
            (other, _) => other,
        });
    }
    debugger.arg(&program);
    let output = try_run_bounded_command(debugger, format!("{DEBUGGER} at `{stop}`"), BUDGET)
        .unwrap_or_else(|error| panic!("{error}"));
    format!(
        "{}{}",
        String::from_utf8_lossy(&output.stdout),
        String::from_utf8_lossy(&output.stderr)
    )
}

/// The lines that `WHERE` reported, in order.
fn lines_reported(transcript: &str) -> Vec<usize> {
    transcript
        .lines()
        .filter(|line| line.starts_with("#0 ") || line.starts_with("frame #0"))
        .filter_map(|line| {
            let place = &line[line.rfind("ledger.hew:")? + "ledger.hew:".len()..];
            let digits = place.split(|c: char| !c.is_ascii_digit()).next()?;
            digits.parse().ok()
        })
        .collect()
}

#[test]
fn stepping_through_a_handler_visits_each_line_once() {
    let commands: Vec<&str> = ["WHERE", "NEXT"]
        .repeat(6)
        .into_iter()
        .chain(["WHERE"])
        .collect();
    let transcript = stepping_session("let before = total;", &commands);

    let first = line_of("let before = total;");
    let expected: Vec<usize> = (first..=line_of("settled + before") + 1).collect();
    assert_eq!(lines_reported(&transcript), expected, "{transcript}");
}

#[test]
fn a_line_breakpoint_is_one_location() {
    let transcript = session("let before = total;", &["WHERE"]);
    assert!(
        !transcript.contains("locations"),
        "one line of one handler is one location:\n{transcript}"
    );
}

#[test]
fn a_handler_shows_its_actor_fields() {
    let transcript = session("sleep(1ms);", &["LOCALS", "continue", "LOCALS"]);
    let totals: Vec<&str> = transcript
        .lines()
        .filter_map(|line| line.trim().rsplit_once("total = "))
        .map(|(_, value)| value)
        .collect();
    assert_eq!(totals, ["3", "7"], "{transcript}");
}

/// Stepping on from a `yield` leaves the generator. It must not pass through
/// one of the generator's earlier lines on the way.
#[test]
fn stepping_past_a_yield_leaves_the_generator() {
    let transcript = stepping_session("yield shown;", &["WHERE", "NEXT", "WHERE"]);
    let lines = lines_reported(&transcript);
    assert_eq!(lines[0], line_of("yield shown;"), "{transcript}");
    let caller = line_of("fn main()");
    assert!(lines[1..].iter().all(|line| *line > caller), "{transcript}");
}

/// Each result is stored after its call has suspended `main`, so the store
/// opens a block of its own.
#[test]
fn a_local_holds_its_value_on_the_next_line() {
    for (stop, local) in [("let second =", "first"), ("let base =", "second")] {
        let transcript = session(stop, &["LOCALS"]);
        let shown = transcript
            .lines()
            .find(|line| line.contains(&format!("{local} = ")))
            .unwrap_or_else(|| panic!("no `{local}` at `{stop}`:\n{transcript}"));
        assert!(
            !shown.contains("optimized out") && !shown.contains("not available"),
            "`{local}` has no value at `{stop}`:\n{transcript}"
        );
    }
}

/// The scope closes between the last line and the return, which must not show
/// the closing brace first.
#[test]
fn a_closure_that_ends_in_a_name_steps_in_order() {
    let transcript = stepping_session("let moved = n + base;", &["WHERE", "NEXT", "WHERE"]);
    let first = line_of("let moved = n + base;");
    assert_eq!(
        lines_reported(&transcript),
        [first, first + 1],
        "{transcript}"
    );
}

#[test]
fn a_closure_shows_what_it_captured() {
    let transcript = session("        moved", &["LOCALS"]);
    for local in ["moved = 105", "base = 100"] {
        assert!(transcript.contains(local), "no `{local}` in:\n{transcript}");
    }
}

/// An optimized program inlines a handler into the code that starts its turn.
/// The lldb in Xcode 16 doesn't find an inlined function by name, and lldb
/// has no values for an inlined handler's parameters on macOS.
#[test]
fn an_optimized_handler_keeps_its_name_and_lines() {
    let first = line_of("let before = total;");
    let (stop, shown) = if DEBUGGER == "gdb" {
        ("break Ledger.record".to_owned(), "amount=3")
    } else {
        (
            format!("breakpoint set --file ledger.hew --line {first}"),
            "Ledger.record",
        )
    };
    let transcript = session_with(&["-g", "--opt-level", "2"], &stop, &["WHERE"]);
    let lines = lines_reported(&transcript);
    let handler = line_of("receive fn record")..=line_of("settled + before") + 1;
    assert!(
        lines.len() == 1 && handler.contains(&lines[0]) && transcript.contains(shown),
        "{transcript}"
    );
}
