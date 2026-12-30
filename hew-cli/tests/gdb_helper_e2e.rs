//! Drives gdb with the helper that `hew debug` loads, `scripts/debug/hew-gdb.py`.
#![cfg(any(target_os = "linux", target_os = "freebsd"))]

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

/// What gdb prints for `commands`, run over [`PROGRAM`] with the helper loaded.
fn gdb(commands: &[&str]) -> String {
    gdb_over(PROGRAM, commands)
}

fn gdb_over(program: &str, commands: &[&str]) -> String {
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
    let mut gdb = Command::new("gdb");
    gdb.env("LC_ALL", "C.UTF-8")
        .args(["-q", "-batch", "-nx", "-x"])
        .arg(repo_root().join("scripts/debug/hew-gdb.py"));
    for command in commands {
        gdb.args(["-ex", command]);
    }
    gdb.arg(&binary);
    let output = try_run_bounded_command(gdb, "gdb with the Hew helper", BUDGET)
        .unwrap_or_else(|error| panic!("{error}"));
    format!(
        "{}{}",
        String::from_utf8_lossy(&output.stdout),
        String::from_utf8_lossy(&output.stderr)
    )
}

fn line_of(text: &str) -> usize {
    1 + PROGRAM
        .lines()
        .position(|line| line.contains(text))
        .unwrap_or_else(|| panic!("the program has no line with `{text}`"))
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
fn a_waiting_actor_shows_its_wait_and_its_stack() {
    // The program ticks until both turns are parked.
    let until_parked = "python \
        while gdb.execute('hew-actors', to_string=True).count('suspended') < 2: \
            gdb.execute('continue', to_string=True)";
    let transcript = gdb_over(
        WAITING,
        &[
            "hew-break tick",
            "run",
            until_parked,
            "hew-actors",
            "hew-actor 1",
            "hew-actor 2 frame function Front.ask",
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
