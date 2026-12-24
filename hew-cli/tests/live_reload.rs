//! `hew live`: replacing the code of a running program.
//!
//! Each test starts a program that reports what its code does, saves edits,
//! and waits for the output they cause. Nothing here depends on how long a
//! compile takes: a step ends when its line appears.
#![cfg(any(
    all(target_os = "linux", target_env = "gnu"),
    target_os = "freebsd",
    target_os = "macos"
))]

mod support;

use std::io::{BufRead, BufReader, Write};
use std::path::PathBuf;
use std::process::{Child, Command, Stdio};
use std::sync::mpsc;
use std::time::Duration;

use support::{hew_binary, require_codegen};

/// Only a hang reaches this.
const LIMIT: Duration = Duration::from_secs(120);

struct Live {
    child: Child,
    lines: mpsc::Receiver<String>,
    seen: Vec<String>,
    directory: tempfile::TempDir,
}

impl Live {
    fn start(files: &[(&str, &str)], arguments: &[&str]) -> Self {
        require_codegen();
        let directory = support::tempdir();
        for (name, text) in files {
            let path = directory.path().join(name);
            std::fs::create_dir_all(path.parent().expect("a file has a parent"))
                .expect("create source directory");
            std::fs::write(path, text).expect("write source");
        }
        let mut child = Command::new(hew_binary())
            .arg("live")
            .args(arguments)
            .arg("--opt-level=0")
            .arg("app.hew")
            .current_dir(directory.path())
            .stdin(Stdio::piped())
            .stdout(Stdio::piped())
            .stderr(Stdio::piped())
            .spawn()
            .expect("start hew live");
        let (sender, lines) = mpsc::channel();
        let output = child.stdout.take().expect("piped stdout");
        let errors = child.stderr.take().expect("piped stderr");
        let copy = sender.clone();
        std::thread::spawn(move || {
            for line in BufReader::new(output).lines().map_while(Result::ok) {
                let _ = copy.send(line);
            }
        });
        std::thread::spawn(move || {
            for line in BufReader::new(errors).lines().map_while(Result::ok) {
                let _ = sender.send(line);
            }
        });
        Self {
            child,
            lines,
            seen: Vec::new(),
            directory,
        }
    }

    /// The next line containing `text`.
    fn wait(&mut self, text: &str) -> String {
        loop {
            let line = self.lines.recv_timeout(LIMIT).unwrap_or_else(|error| {
                panic!("no `{text}` ({error}) in:\n{}", self.seen.join("\n"))
            });
            self.seen.push(line.clone());
            if line.contains(text) {
                return line;
            }
        }
    }

    fn path(&self, name: &str) -> PathBuf {
        self.directory.path().join(name)
    }

    /// Save an edit the way editors do: write beside the file, then rename.
    fn edit(&self, name: &str, from: &str, to: &str) {
        let path = self.path(name);
        let source = std::fs::read_to_string(&path).expect("read source");
        assert!(source.contains(from), "`{from}` is not in {name}");
        let saved = self.path("saved.tmp");
        std::fs::write(&saved, source.replace(from, to)).expect("write edit");
        std::fs::rename(saved, path).expect("save edit");
    }

    fn enter(&mut self, line: &str) {
        let input = self.child.stdin.as_mut().expect("piped stdin");
        writeln!(input, "{line}").expect("type a line");
    }
}

impl Drop for Live {
    fn drop(&mut self) {
        // Two interrupts: the program may be asleep in `main`, and the second
        // ends it at once. The command then removes its build directory.
        for _ in 0..2 {
            // SAFETY: the child has not been waited for, so its identifier is
            // still its own.
            unsafe { libc::kill(self.child.id().cast_signed(), libc::SIGINT) };
            std::thread::sleep(Duration::from_millis(100));
        }
        let _ = self.child.wait();
    }
}

/// The count on a `label <n>` line.
fn count(line: &str) -> i64 {
    line.rsplit(' ')
        .next()
        .and_then(|number| number.parse().ok())
        .unwrap_or_else(|| panic!("no count in `{line}`"))
}

const COUNTER: &str = r#"actor Counter {
    var count: i64 = 0;

    receive fn next() -> i64 {
        count = count + 1;
        count
    }
}

fn label() -> string {
    "first"
}

fn main() {
    let counter = spawn Counter;
    loop {
        if let .Ok(count) = counter.next() {
            println(f"{label()} {count}");
        }
        sleep(20ms);
    }
}
"#;

#[test]
fn an_edit_replaces_code_and_keeps_state() {
    let mut live = Live::start(&[("app.hew", COUNTER)], &[]);
    let before = count(&live.wait("first "));

    live.edit("app.hew", "\"first\"", "\"second\"");
    let applied = live.wait("hew live: applied");
    assert!(
        applied.contains("applied label in") && applied.contains("1 running actor kept its state"),
        "{applied}"
    );
    assert!(count(&live.wait("second ")) > before);

    // A handler, now through the second generation's slots.
    live.edit("app.hew", "count = count + 1;", "count = count + 1000000;");
    live.wait("hew live: applied Counter.next in");
    let next = count(&live.wait("second 1"));
    assert!(next > 1_000_000 && next % 1_000_000 != 0, "{next}");
}

#[test]
fn a_new_handler_keeps_the_messages_of_the_others() {
    let mut live = Live::start(&[("app.hew", COUNTER)], &[]);
    live.wait("first ");
    // Declared first, it would otherwise take the position of `next`.
    live.edit(
        "app.hew",
        "    receive fn next",
        "    receive fn reset() {\n        count = 0;\n    }\n\n    receive fn next",
    );
    live.wait("hew live: applied Counter.reset in");
    let before = count(&live.wait("first "));
    assert!(before > 1, "`next` was answered by `reset`");
    assert!(count(&live.wait("first ")) > before);
}

#[test]
fn a_change_that_does_not_compile_leaves_the_program_running() {
    let mut live = Live::start(&[("app.hew", COUNTER)], &[]);
    let before = count(&live.wait("first "));
    live.edit("app.hew", "count + 1;", "count + missing;");
    live.wait("E_UNDEFINED_VARIABLE");
    live.wait("hew live: not applied. The program keeps running its last version.");
    assert!(count(&live.wait("first ")) > before);
    live.edit("app.hew", "count + missing;", "count + 1;");
    live.wait("hew live: the source matches the running program again.");
}

#[test]
fn data_that_no_longer_fits_waits_for_a_restart() {
    let mut live = Live::start(&[("app.hew", COUNTER)], &[]);
    live.wait("first ");
    live.edit(
        "app.hew",
        "var count: i64 = 0;",
        "var count: i64 = 0;\n    var last: string = \"\";",
    );
    let refused = live.wait("hew live: not applied");
    assert!(
        refused.contains("the fields of Counter changed"),
        "{refused}"
    );
    assert!(count(&live.wait("first ")) > 1);
    live.enter("r");
    live.wait("hew live: running app.hew");
    assert_eq!(count(&live.wait("first ")), 1);

    // After the restart, edits apply to the new version.
    live.edit("app.hew", "\"first\"", "\"second\"");
    live.wait("hew live: applied label in");
    live.wait("second ");
}

#[test]
fn swapped_fields_of_one_type_do_not_fit() {
    let source = r#"type Point {
    x: i64;
    y: i64;
}

actor Keeper {
    var at: Point = Point { x: 1, y: 2 };

    receive fn show() -> string {
        f"x={at.x} y={at.y}"
    }
}

fn main() {
    let keeper = spawn Keeper;
    loop {
        if let .Ok(text) = keeper.show() {
            println(text);
        }
        sleep(20ms);
    }
}
"#;
    let mut live = Live::start(&[("app.hew", source)], &["--restart"]);
    live.wait("x=1 y=2");
    live.edit("app.hew", "x: i64;\n    y: i64;", "y: i64;\n    x: i64;");
    live.wait("hew live: restarting, because the fields of Keeper changed.");
    live.wait("x=1 y=2");
}

#[test]
fn a_crash_is_fixed_while_its_supervisor_runs() {
    let source = r#"actor Worker {
    receive fn work() -> string {
        panic("broken")
    }
}

supervisor App {
    strategy: one_for_one;
    intensity: 100000 within 1s;
    child worker: Worker;
}

fn main() {
    let app = spawn App;
    loop {
        match app.worker.work() {
            .Ok(text) => println(text),
            .Err(_) => println("failed"),
        }
        sleep(20ms);
    }
}
"#;
    let mut live = Live::start(&[("app.hew", source)], &[]);
    live.wait("failed");
    live.edit("app.hew", "panic(\"broken\")", "\"fixed\"");
    live.wait("hew live: applied Worker.work in");
    live.wait("fixed");
    // The next fault names the line of the code that is running now.
    live.edit(
        "app.hew",
        "        \"fixed\"",
        "\n\n        panic(\"again\")",
    );
    let fault = live.wait("again");
    assert!(fault.contains("app.hew:5:"), "{fault}");
}

#[test]
fn an_edit_to_an_imported_module_applies() {
    let app = r#"import render;

fn main() {
    loop {
        println(render.line(1));
        sleep(20ms);
    }
}
"#;
    let module = "pub fn line(n: i64) -> string {\n    f\"line {n}\"\n}\n";
    let mut live = Live::start(&[("app.hew", app), ("render.hew", module)], &[]);
    live.wait("line 1");
    live.edit("render.hew", "line {n}", "LINE {n}");
    live.wait("hew live: applied line in");
    live.wait("LINE 1");
}

#[test]
fn a_program_that_ended_runs_again_on_the_next_change() {
    let mut live = Live::start(
        &[("app.hew", "fn main() {\n    println(\"one\");\n}\n")],
        &[],
    );
    live.wait("one");
    live.wait("hew live: the program ended");
    live.edit("app.hew", "one", "two");
    live.wait("two");
}

#[test]
fn a_change_reaches_the_native_code_of_its_package() {
    let app = r#"extern "C" {
    fn app_scale(value: i32) -> i32;
}

fn scaled() -> i32 {
    unsafe { app_scale(1) }
}

fn main() {
    loop {
        println(f"scaled {scaled()}");
        sleep(20ms);
    }
}
"#;
    let manifest = r#"[package]
name = "app"
version = "0.1.0"
edition = "2026"
description = "A package with C code"

[native]
sources = ["scale.c"]
"#;
    let mut live = Live::start(
        &[
            ("app.hew", app),
            ("hew.toml", manifest),
            (
                "scale.c",
                "static int calls;\nint app_scale(int value) { calls = 1; return value * 100 + calls; }\n",
            ),
        ],
        &[],
    );
    live.wait("scaled 101");
    live.edit("app.hew", "app_scale(1)", "app_scale(2)");
    live.wait("hew live: applied scaled in");
    live.wait("scaled 201");
}
