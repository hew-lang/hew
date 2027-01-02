//! Drives gdb and lldb with the helpers that `hew debug` loads from
//! `scripts/debug`.
//!
//! gdb runs on Linux and FreeBSD, lldb on macOS. On Linux with lldb installed,
//! `--run-ignored all` runs the lldb tests too.
#![cfg(any(target_os = "linux", target_os = "macos", target_os = "freebsd"))]

mod support;

use std::process::Command;
use std::time::Duration;

use support::{hew_binary, repo_root, tempdir, try_run_bounded_command};

/// Opening a program indexes the runtime's debug information, which can take
/// minutes on a cold cache.
const BUDGET: Duration = Duration::from_mins(5);

const PROGRAM: &str = r#"type Point {
    x: i64;
    y: f64;
}

type Pair<A, B> {
    left: A;
    right: B;
}

enum Shape {
    Empty;
    Circle(f64);
    Box { w: i64; h: i64; }
}

actor Echo {
    let label: string;

    receive fn say(word: string) -> string {
        f"{label}{word}"
    }

    receive fn split(by: i64) -> i64 {
        10 / by
    }
}

fn swap<A, B>(pair: Pair<A, B>) -> Pair<B, A> {
    Pair { left: pair.right, right: pair.left }
}

fn look(shapes: Vec<Shape>, words: HashMap<string, i64>, wait: duration, echo: Echo) {
    let ok: Result<Point, string> = .Ok(Point { x: 1, y: 2.5 });
    let bad: Result<Point, string> = .Err("nope");
    let none: Option<string> = .None;
    let nested: Option<Option<i64>> = .Some(.Some(5));
    let letter = 'é';
    var seen: HashSet<i64> = HashSet.new();
    seen.insert(42);
    println("ready");
    println(f"{ok:?} {bad:?} {none:?} {nested:?} {letter} {seen.len()} {shapes.len()} {words.len()} {wait}");
    let _ = echo.say("x");
}

fn main() {
    var words: HashMap<string, i64> = HashMap.new();
    words.insert("one", 1);
    look([.Empty, .Circle(1.5), .Box { w: 3, h: 4 }], words, 1500ms, spawn Echo { label: "e" });
    let swapped = swap(Pair { left: 1, right: "two" });
    println(swapped.left);
    let turned = swap(swapped);
    println(turned.left);
    let failing = spawn Echo { label: "f" };
    let _ = failing.split(0);
}
"#;

const WAITING: &str = r#"actor Slow {
    receive fn work(name: string) -> i64 {
        sleep(1h);
        name.len()
    }
}

actor Front {
    let slow: Slow;

    receive fn ask(n: i64) -> i64 {
        match slow.work(f"job {n}") {
            .Ok(value) => value,
            .Err(_) => 0,
        }
    }
}

fn tick() {
    println("tick");
}

fn main() {
    let front = spawn Front { slow: spawn Slow };
    let _pending = fork { front.ask(7) };
    loop {
        sleep(1ms);
        tick();
    }
}
"#;

const STEPS: &str = r#"actor Counter {
    var total: i64 = 0;

    receive fn add(amount: i64) -> i64 {
        total += amount;
        total
    }
}

fn apply(f: fn(i64) -> i64, n: i64) -> i64 {
    f(n)
}

fn main() {
    let base = 100;
    let counter = spawn Counter;
    let moved = apply(|n: i64| -> i64 {
        let sum = n + base;
        sum
    }, 5);
    println(apply(|n: i64| n * 2, 5));
    let first = counter.add(moved);
    println(f"{first:?}");
}
"#;

/// What a debugger prints for `commands`, run over `program` with its helper
/// loaded.
fn transcript(program: &str, debugger: Debugger, commands: &[&str]) -> String {
    let dir = tempdir();
    let source = dir.path().join("values.hew");
    std::fs::write(&source, program).expect("write the program");
    let binary = hew_testutil::compiled_binary_path(dir.path(), "values");
    let build = Command::new(hew_binary())
        .args(["build", "-g"])
        .arg(&source)
        .arg("-o")
        .arg(&binary)
        .output()
        .expect("run hew build -g");
    assert!(
        build.status.success(),
        "hew build -g failed:\n{}",
        String::from_utf8_lossy(&build.stderr)
    );
    let scripts = repo_root().join("scripts/debug");
    let (name, option) = match debugger {
        Debugger::Gdb => ("gdb", "-ex"),
        Debugger::Lldb => ("lldb", "-o"),
    };
    let mut command = Command::new(name);
    command.env("LC_ALL", "C.UTF-8");
    match debugger {
        Debugger::Gdb => command
            .args(["-q", "-batch", "-nx", "-x"])
            .arg(scripts.join("hew-gdb.py")),
        Debugger::Lldb => command
            .args(["--batch", "--no-lldbinit", "-o"])
            .arg(format!(
                "command script import \"{}\"",
                scripts.join("hew_lldb.py").display()
            )),
    };
    for text in commands {
        command.args([option, text]);
    }
    command.arg(&binary);
    let output = try_run_bounded_command(command, "a debugger with the Hew helper", BUDGET)
        .unwrap_or_else(|error| panic!("{error}"));
    format!(
        "{}{}",
        String::from_utf8_lossy(&output.stdout),
        String::from_utf8_lossy(&output.stderr)
    )
}

#[derive(Clone, Copy)]
enum Debugger {
    #[cfg_attr(target_os = "macos", expect(dead_code, reason = "gdb can't run there"))]
    Gdb,
    Lldb,
}

fn line_of(text: &str) -> usize {
    line_in(PROGRAM, text)
}

fn line_in(program: &str, text: &str) -> usize {
    1 + program
        .lines()
        .position(|line| line.contains(text))
        .unwrap_or_else(|| panic!("the program has no line with `{text}`"))
}

#[cfg(not(target_os = "macos"))]
mod gdb {
    use super::{line_in, line_of, transcript, Debugger, PROGRAM, STEPS, WAITING};

    fn gdb(commands: &[&str]) -> String {
        transcript(PROGRAM, Debugger::Gdb, commands)
    }

    #[test]
    fn values_show_in_their_hew_shape() {
        let stop = format!("break values.hew:{}", line_of("println(\"ready\")"));
        let transcript = gdb(&[&stop, "run", "info args", "info locals"]);
        for shown in [
            "shapes = Vec(3) = {Empty, Circle = {1.5}, Box = {w = 3, h = 4}}",
            "words = HashMap(1) = {[\"one\"] = 1}",
            "wait = 1.5s",
            "ok = Ok = {{x = 1, y = 2.5}}",
            "bad = Err = {\"nope\"}",
            "none = None",
            "nested = Some = {Some = {5}}",
            "letter = 'é'",
            "seen = HashSet(1) = {42}",
        ] {
            assert!(
                transcript.lines().any(|line| line == shown),
                "no `{shown}` in:\n{transcript}"
            );
        }
        assert!(
            transcript
                .lines()
                .any(|line| line.starts_with("echo = Echo 0x")),
            "an actor handle names its actor:\n{transcript}"
        );
    }

    #[test]
    fn a_backtrace_holds_only_the_program() {
        let transcript = gdb(&["hew-break swap", "run", "bt"]);
        let frames: Vec<&str> = transcript
            .lines()
            .filter(|line| line.starts_with('#'))
            .collect();
        assert_eq!(frames.len(), 2, "{transcript}");
        assert!(frames[0].contains("swap<i64, string> ("), "{transcript}");
        assert!(frames[1].contains(" main ("), "{transcript}");
    }

    #[test]
    fn a_name_breaks_on_every_form_of_a_generic_function() {
        let transcript = gdb(&["hew-break swap", "run", "continue"]);
        for form in ["swap<i64, string> (", "swap<string, i64> ("] {
            assert!(transcript.contains(form), "no `{form}` in:\n{transcript}");
        }
    }

    #[test]
    fn a_handler_stop_lists_the_running_actor() {
        let transcript = gdb(&["hew-break-receive Echo say", "run", "hew-actors"]);
        let row = transcript
            .lines()
            .find(|line| line.contains("Echo.say") && !line.contains("hit Breakpoint"))
            .unwrap_or_else(|| panic!("no row for the actor in:\n{transcript}"));
        let cells: Vec<&str> = row.split_whitespace().collect();
        assert_eq!(cells[1..4], ["Echo", "running", "Echo.say"], "{transcript}");
    }

    #[test]
    fn a_failure_stops_on_the_hew_line_that_failed() {
        let transcript = gdb(&["break hew_fault_raise", "run", "print by"]);
        let line = line_of("10 / by");
        assert!(
            transcript.contains(&format!("in Echo.split (by=0) at values.hew:{line}"))
                && transcript.contains("$1 = 0"),
            "{transcript}"
        );
    }

    #[test]
    fn a_step_out_of_a_handler_ends_on_the_next_hew_line() {
        let stop = format!("break values.hew:{}", line_in(STEPS, "total += amount") + 1);
        let transcript = transcript(STEPS, Debugger::Gdb, &[&stop, "run", "next", "next"]);
        let landed = format!("{}\t    println", line_in(STEPS, "println(f"));
        assert!(
            transcript.contains("main.resume () at values.hew") && transcript.contains(&landed),
            "{transcript}"
        );
    }

    #[test]
    fn a_step_goes_into_a_closure_and_back_out() {
        let stop = format!("break values.hew:{}", line_in(STEPS, "f(n)"));
        let transcript = transcript(
            STEPS,
            Debugger::Gdb,
            &[&stop, "run", "step", "next", "next", "continue", "step"],
        );
        let shown: Vec<usize> = transcript
            .lines()
            .filter_map(|line| line.split_once('\t')?.0.parse().ok())
            .collect();
        let call = line_in(STEPS, "f(n)");
        let body = line_in(STEPS, "let sum");
        let short = line_in(STEPS, "n * 2");
        assert_eq!(
            shown,
            [call, body, body + 1, call + 1, call, short],
            "{transcript}"
        );
    }

    const NAP: &str = "\
fn nap(n: i64) -> i64 {
    sleep(20ms);
    n + 1
}

fn main() {
    let rested = nap(1);
    println(rested);
}
";

    #[test]
    fn next_passes_over_a_function_that_sleeps() {
        let call = line_in(NAP, "nap(1)");
        let stop = format!("break values.hew:{call}");
        let transcript = transcript(NAP, Debugger::Gdb, &[&stop, "run", "next"]);
        assert!(
            transcript.contains(&format!("\n{}\t", call + 1)),
            "{transcript}"
        );
    }

    #[test]
    fn next_stops_at_a_breakpoint_in_the_function_it_passes_over() {
        let inside = line_in(NAP, "n + 1");
        for kind in ["break", "tbreak"] {
            let stop = format!("break values.hew:{}", line_in(NAP, "nap(1)"));
            let inner = format!("{kind} values.hew:{inside}");
            let transcript = transcript(NAP, Debugger::Gdb, &[&stop, &inner, "run", "next"]);
            assert!(
                transcript.contains(&format!("\n{inside}\t")),
                "{transcript}"
            );
        }
    }

    #[test]
    fn a_waiting_actor_shows_its_wait_and_its_stack() {
        // The program ticks until both turns are parked.
        let until_parked = "python \
            while gdb.execute('hew-actors', to_string=True).count('suspended') < 2: \
                gdb.execute('continue', to_string=True)";
        let transcript = transcript(
            WAITING,
            Debugger::Gdb,
            &[
                "hew-break tick",
                "run",
                until_parked,
                "hew-actors",
                "hew-actor 1",
                "hew-actor 2 frame",
                "echo back\\n",
                "bt",
            ],
        );
        let row = |handler: &str| {
            transcript
                .lines()
                .find(|line| line.contains("suspended") && line.contains(handler))
                .unwrap_or_else(|| panic!("no row for {handler} in:\n{transcript}"))
        };
        assert!(row("Slow.work").contains(" sleep "), "{transcript}");
        assert!(row("Front.ask").contains(" reply, Slow 1 "), "{transcript}");
        assert!(
            transcript.contains("in Slow.work (name=\"job 7\") at values.hew:3"),
            "{transcript}"
        );
        assert!(
            transcript.contains("in Front.ask (n=7) at values.hew:12"),
            "{transcript}"
        );
        let (_, after) = transcript
            .rsplit_once("back\n")
            .expect("the last backtrace follows");
        assert!(after.starts_with("#0  tick ("), "{transcript}");
    }
}

mod lldb {
    use super::{line_in, line_of, transcript, Debugger, PROGRAM, STEPS, WAITING};

    fn lldb(commands: &[&str]) -> String {
        transcript(PROGRAM, Debugger::Lldb, commands)
    }

    #[cfg_attr(not(target_os = "macos"), ignore = "needs lldb")]
    #[test]
    fn values_show_in_their_hew_shape() {
        let stop = format!(
            "breakpoint set -f values.hew -l {}",
            line_of("println(\"ready\")")
        );
        let transcript = lldb(&[&stop, "run", "hew-bt", "frame variable"]);
        let frame = transcript
            .lines()
            .find(|line| line.starts_with("#0  look ("))
            .unwrap_or_else(|| panic!("no frame for `look` in:\n{transcript}"));
        for shown in [
            "shapes=Vec(3) {Empty, Circle(1.5), Box(w = 3, h = 4)}",
            "words=HashMap(1) {\"one\": 1}",
            "wait=1.5s",
            "echo=Echo 0x",
        ] {
            assert!(frame.contains(shown), "no `{shown}` in:\n{frame}");
        }
        let locals = transcript
            .split_once("(lldb) frame variable")
            .expect("the locals follow")
            .1
            .split_whitespace()
            .collect::<Vec<_>>()
            .join(" ");
        for shown in [
            "ok = Ok { _0 = { x = 1 y = 2.5 } }",
            "bad = Err { _0 = \"nope\" }",
            "none = None",
            "nested = Some { _0 = Some { _0 = 5 } }",
            "letter = 'é'",
            "HashSet(1) {42}",
        ] {
            assert!(locals.contains(shown), "no `{shown}` in:\n{transcript}");
        }
    }

    #[cfg_attr(not(target_os = "macos"), ignore = "needs lldb")]
    #[test]
    fn a_name_breaks_on_every_form_of_a_generic_function() {
        let transcript = lldb(&["hew-break swap", "run", "hew-bt", "continue", "hew-bt"]);
        let frames: Vec<&str> = transcript
            .lines()
            .filter(|line| line.starts_with('#'))
            .collect();
        assert_eq!(frames.len(), 4, "{transcript}");
        assert!(frames[0].contains("  swap<i64, string> ("), "{transcript}");
        assert!(frames[2].contains("  swap<string, i64> ("), "{transcript}");
        for main in [frames[1], frames[3]] {
            assert!(main.contains("  main ("), "{transcript}");
        }
    }

    #[cfg_attr(not(target_os = "macos"), ignore = "needs lldb")]
    #[test]
    fn a_handler_stop_lists_the_running_actor() {
        let transcript = lldb(&["hew-break-receive Echo say", "run", "hew-actors"]);
        let row = transcript
            .lines()
            .find(|line| line.contains(" running "))
            .unwrap_or_else(|| panic!("no row for the actor in:\n{transcript}"));
        let cells: Vec<&str> = row.split_whitespace().collect();
        assert_eq!(cells[1..4], ["Echo", "running", "Echo.say"], "{transcript}");
    }

    #[cfg_attr(not(target_os = "macos"), ignore = "needs lldb")]
    #[test]
    fn a_failure_stops_on_the_hew_line_that_failed() {
        let transcript = lldb(&[
            "breakpoint set -n hew_fault_raise",
            "run",
            "frame variable by",
        ]);
        let line = line_of("10 / by");
        assert!(
            transcript.contains(&format!("Echo.split(by=0) at values.hew:{line}"))
                && transcript.contains("(i64) by = 0"),
            "{transcript}"
        );
    }

    /// The line of each stop.
    fn stops(transcript: &str) -> Vec<usize> {
        transcript
            .lines()
            .filter(|line| line.trim_start().starts_with("frame #0: "))
            .map(|line| {
                let (_, place) = line
                    .split_once(" at values.hew:")
                    .unwrap_or_else(|| panic!("a stop outside Hew in:\n{transcript}"));
                place
                    .split(':')
                    .next()
                    .and_then(|line| line.parse().ok())
                    .unwrap_or_else(|| panic!("no line in `{place}`"))
            })
            .collect()
    }

    #[cfg_attr(not(target_os = "macos"), ignore = "needs lldb")]
    #[test]
    fn a_step_out_of_a_handler_ends_on_the_next_hew_line() {
        let handler = line_in(STEPS, "total += amount") + 1;
        let stop = format!("breakpoint set -f values.hew -l {handler}");
        let transcript = transcript(STEPS, Debugger::Lldb, &[&stop, "run", "next", "next"]);
        assert_eq!(
            stops(&transcript),
            [handler, handler + 1, line_in(STEPS, "println(f")],
            "{transcript}"
        );
    }

    #[cfg_attr(not(target_os = "macos"), ignore = "needs lldb")]
    #[test]
    fn a_step_goes_into_a_closure_and_back_out() {
        let call = line_in(STEPS, "f(n)");
        let stop = format!("breakpoint set -f values.hew -l {call}");
        let transcript = transcript(
            STEPS,
            Debugger::Lldb,
            &[&stop, "run", "step", "next", "next", "continue", "step"],
        );
        let body = line_in(STEPS, "let sum");
        let short = line_in(STEPS, "n * 2");
        assert_eq!(
            stops(&transcript),
            [call, body, body + 1, call + 1, call, short],
            "{transcript}"
        );
    }

    #[cfg_attr(not(target_os = "macos"), ignore = "needs lldb")]
    #[test]
    fn a_waiting_actor_shows_its_wait_and_its_stack() {
        // The program ticks until both turns are parked.
        let until_parked = "script while (output.Clear(), \
            lldb.debugger.GetCommandInterpreter().HandleCommand('hew-actors', output), \
            output.GetOutput().count('suspended'))[2] < 2: \
            lldb.debugger.GetSelectedTarget().GetProcess().Continue()";
        let transcript = transcript(
            WAITING,
            Debugger::Lldb,
            &[
                "hew-break tick",
                "run",
                "script output = lldb.SBCommandReturnObject()",
                until_parked,
                "hew-actors",
                "hew-actor 1",
                "hew-actor 2 frame variable n",
                "hew-bt",
            ],
        );
        let row = |handler: &str| {
            transcript
                .lines()
                .find(|line| line.contains("suspended") && line.contains(handler))
                .unwrap_or_else(|| panic!("no row for {handler} in:\n{transcript}"))
        };
        assert!(row("Slow.work").contains(" sleep "), "{transcript}");
        assert!(row("Front.ask").contains(" reply, Slow 1 "), "{transcript}");
        assert!(
            transcript.contains("  Slow.work (name=\"job 7\") at values.hew:3"),
            "{transcript}"
        );
        assert!(transcript.contains("(i64) n = 7"), "{transcript}");
        let (_, after) = transcript
            .rsplit_once("(lldb) hew-bt\n")
            .expect("the last backtrace follows");
        assert!(after.starts_with("#0  tick ("), "{transcript}");
    }
}
