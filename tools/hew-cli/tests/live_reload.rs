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

use std::fmt::Write as _;
use std::io::{BufRead, BufReader, Write};
use std::path::{Path, PathBuf};
use std::process::{Child, Command, Stdio};
use std::sync::mpsc;
use std::time::{Duration, Instant};

use support::{hew_binary, require_codegen};

/// Only a hang reaches this.
const LIMIT: Duration = Duration::from_mins(1);

struct Live {
    child: Child,
    lines: mpsc::Receiver<String>,
    seen: Vec<String>,
    directory: tempfile::TempDir,
}

impl Live {
    fn start(files: &[(&str, &str)], arguments: &[&str]) -> Self {
        let arguments = [arguments, &["app.hew"]].concat();
        Self::start_in(support::tempdir(), files, &arguments, &std::env::temp_dir())
    }

    /// Start in `directory`, with `temporary` as the directory for temporary files.
    fn start_in(
        directory: tempfile::TempDir,
        files: &[(&str, &str)],
        arguments: &[&str],
        temporary: &Path,
    ) -> Self {
        require_codegen();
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
            .current_dir(directory.path())
            .env("TMPDIR", temporary)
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
        let limit = Instant::now() + LIMIT;
        loop {
            let left = limit.saturating_duration_since(Instant::now());
            let line = self.lines.recv_timeout(left).unwrap_or_else(|error| {
                self.seen.dedup();
                panic!("no `{text}` ({error}) in:\n{}", self.seen.join("\n"))
            });
            self.seen.push(line.clone());
            if line.contains(text) {
                return line;
            }
        }
    }

    /// The line containing `printed` from a program that then ended. The
    /// program's output and `hew live`'s report are different streams, so
    /// either can arrive first.
    fn wait_for_end(&mut self, printed: &str) -> String {
        const ENDED: &str = "hew live: the program ended";
        let line = self.wait(printed);
        if !self.seen.iter().any(|seen| seen.contains(ENDED)) {
            self.wait(ENDED);
        }
        line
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

    fn signal(&self, signal: i32) {
        // SAFETY: the child has not been waited for, so its identifier is
        // still its own.
        unsafe { libc::kill(self.child.id().cast_signed(), signal) };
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
            if matches!(self.child.try_wait(), Ok(Some(_))) {
                return;
            }
            self.signal(libc::SIGINT);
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
    live.edit(
        "app.hew",
        "count = count + 1;",
        "count = count + 1000000000;",
    );
    live.wait("hew live: applied Counter.next in");
    // The program's lines and the command's take separate pipes, so lines from
    // before the edit can follow the report. Their counts are far smaller.
    let limit = Instant::now() + LIMIT;
    let next = loop {
        let next = count(&live.wait("second "));
        if next >= 1_000_000_000 {
            break next;
        }
        assert!(Instant::now() < limit, "still the old handler at {next}");
    };
    assert!(next % 1_000_000_000 != 0, "{next}");
}

#[test]
fn edits_to_a_large_program_apply_one_after_another() {
    // Large enough to be compiled in parts, which share a small function, a
    // function that faults and the program's tables.
    let mut source = String::from(
        "fn small(n: i64) -> i64 { n * 3 + 1 }\n\n\
         fn checked(n: i64) -> i64 {\n    if n > 1000000 { panic(\"too large\") }\n    n\n}\n\n\
         actor Counter {\n    var count: i64 = 0;\n\n    \
         receive fn next() -> i64 {\n        count = count + 1;\n        count\n    }\n}\n\n",
    );
    let mut calls = String::new();
    for step in 0..200 {
        write!(
            source,
            "fn step_{step}(items: Vec<string>, n: i64) -> i64 {{\n    \
             var sum = checked(small(n + {step}));\n    \
             for item in items {{\n        \
             sum = sum + item.split(\",\").len() * {step} + item.len();\n        \
             if item.contains(\"b{step}\") {{ sum = sum % 9973; }}\n    }}\n    \
             sum % 9973\n}}\n"
        )
        .unwrap();
        writeln!(calls, "    total = step_{step}(items, total);").unwrap();
    }
    write!(
        source,
        "fn total() -> i64 {{\n    \
         let items: Vec<string> = [\"a,b7\", \"c\", \"d,e,b3\"];\n    \
         var total = 0;\n{calls}    total\n}}\n\n\
         fn label() -> string {{ \"first\" }}\n\n\
         fn main() {{\n    let counter = spawn Counter;\n    loop {{\n        \
         if let .Ok(count) = counter.next() {{\n            \
         println(f\"{{label()}} {{total()}} {{count}}\");\n        }}\n        \
         sleep(20ms);\n    }}\n}}\n"
    )
    .unwrap();
    let total = |line: &str| -> i64 { line.split(' ').nth(1).unwrap().parse().unwrap() };

    let mut live = Live::start(&[("app.hew", &source)], &[]);
    let first = live.wait("first ");

    live.edit("app.hew", "\"first\"", "\"second\"");
    live.wait("hew live: applied label in");
    let second = live.wait("second ");
    assert_eq!(total(&second), total(&first));
    assert!(count(&second) > count(&first));

    // Every part holds a copy of `small`. A new function comes with the edit.
    live.edit(
        "app.hew",
        "n * 3 + 1 }",
        "n * tripled() + 2 }\n\nfn tripled() -> i64 { 3 }",
    );
    live.edit("app.hew", "\"second\"", "\"third\"");
    let third = live.wait("third ");
    assert_ne!(total(&third), total(&first));
    assert!(count(&third) > count(&second));

    // Back to the first source, whose machine code is kept.
    live.edit("app.hew", "n * tripled() + 2 }", "n * tripled() + 1 }");
    live.edit("app.hew", "\"third\"", "\"fourth\"");
    let fourth = live.wait("fourth ");
    assert_eq!(total(&fourth), total(&first));
    assert!(count(&fourth) > count(&third));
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
        refused.contains("the data Counter holds changed"),
        "{refused}"
    );
    assert!(count(&live.wait("first ")) > 1);
    live.enter("r");
    live.wait("hew live: running app.hew");
    // Lines from before the restart can follow the report.
    let limit = Instant::now() + LIMIT;
    while count(&live.wait("first ")) != 1 {
        assert!(Instant::now() < limit, "the program did not restart");
    }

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
    live.wait("hew live: restarting, because the data Keeper holds changed.");
    live.wait("hew live: running app.hew");
    live.wait("x=1 y=2");
}

#[test]
fn held_vec_of_plain_struct_restarts_when_element_shape_changes() {
    let source = r#"type Point {
    x: i64;
    y: i64;
}

actor Keeper {
    var items: Vec<Point> = [Point { x: 1, y: 2 }];

    receive fn show() -> string {
        let p = items[0];
        f"x={p.x} y={p.y}"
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
    live.edit(
        "app.hew",
        "    x: i64;\n    y: i64;",
        "    y: i64;\n    x: i64;",
    );
    live.wait("hew live: restarting, because the data Keeper holds changed.");
    live.wait("hew live: running app.hew");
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
fn an_actor_that_crashed_is_named_until_a_restart() {
    let mut live = Live::start(&[("app.hew", COUNTER)], &[]);
    live.wait("first ");
    live.edit("app.hew", "count = count + 1;", "panic(\"broken\");");
    live.wait("broken");
    live.edit("app.hew", "panic(\"broken\");", "count = count + 100;");
    live.wait("hew live: applied Counter.next in");
    live.wait("hew live: no Counter is running, because it crashed earlier");
    live.enter("r");
    live.wait("first 100");
}

#[test]
fn an_edit_to_an_imported_module_applies() {
    let app = r"import render;

fn main() {
    loop {
        println(render.line(1));
        sleep(20ms);
    }
}
";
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
    live.wait_for_end("one");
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

    // The C code itself is part of the program, not of a change to it.
    live.edit("scale.c", "value * 100", "value * 1000");
    live.wait("hew live: not applied, because its native code changed");
    live.enter("r");
    live.wait("scaled 2001");
}

/// Two modules with an actor of one name, whose handlers differ in order.
fn worker(fields: &str, handlers: [&str; 2]) -> String {
    let [first, second] = handlers
        .map(|name| format!("    receive fn {name}() -> string {{ f\"{name} {{a}} {{b}}\" }}\n"));
    format!("pub actor Worker {{\n{fields}\n{first}{second}}}\n")
}

const WORKERS: &str = r#"import one;
import two;

fn label() -> string {
    "v0"
}

fn main() {
    let first = spawn one.Worker { a: 1, b: 2 };
    let second = spawn two.Worker { a: 3, b: 4 };
    loop {
        if let .Ok(left) = first.get() {
            if let .Ok(right) = second.get() {
                println(f"{label()} {left} {right}");
            }
        }
        sleep(20ms);
    }
}
"#;

#[test]
fn actors_of_one_name_in_two_modules_are_compared_apart() {
    let fields = "    let a: i64;\n    let b: i64;";
    let mut live = Live::start(
        &[
            ("app.hew", WORKERS),
            ("one.hew", &worker(fields, ["get", "other"])),
            ("two.hew", &worker(fields, ["other", "get"])),
        ],
        &[],
    );
    live.wait("v0 get 1 2 get 3 4");
    live.edit("app.hew", "\"v0\"", "\"v1\"");
    live.wait("hew live: applied label in");
    live.wait("v1 get 1 2 get 3 4");

    live.edit("one.hew", fields, "    let b: i64;\n    let a: i64;");
    live.wait("hew live: not applied, because the data Worker holds changed");
}

#[test]
fn a_supervisor_whose_children_moved_is_not_given_to_new_code() {
    let app = r#"actor One {
    receive fn who() -> string { "one" }
}

actor Two {
    receive fn who() -> string { "two" }
}

supervisor App {
    child one: One;
    child two: Two;
}

fn step(app: App) {
    if let .Ok(name) = app.two.who() {
        println(f"v0 {name}");
    }
}

fn main() {
    let app = spawn App;
    loop {
        step(app);
        sleep(20ms);
    }
}
"#;
    let mut live = Live::start(&[("app.hew", app)], &[]);
    live.wait("v0 two");
    let edited = app
        .replace(
            "one: One;\n    child two: Two",
            "two: Two;\n    child one: One",
        )
        .replace("v0", "v1");
    live.edit("app.hew", app, &edited);
    let applied = live.wait("hew live: applied");
    assert!(
        applied.contains("A restart is needed to pick up main's call to step and App"),
        "{applied}"
    );
    live.wait("v0 two");
    live.enter("r");
    live.wait("v1 two");
    assert!(!live.seen.iter().any(|line| line.contains("v1 one")));
}

#[test]
fn a_module_that_does_not_compile_is_watched() {
    let app = "import util.render;\nfn main() { loop { println(render.page()); sleep(20ms); } }\n";
    let mut live = Live::start(
        &[
            ("app.hew", app),
            ("util/render.hew", "pub fn page() -> string { missing }\n"),
        ],
        &[],
    );
    live.wait("waiting for a change that compiles");
    live.edit("util/render.hew", "missing", "\"found\"");
    live.wait("found");

    // A restart that does not build leaves the program running.
    live.edit("util/render.hew", "\"found\"", "missing");
    live.wait("hew live: not applied");
    live.enter("r");
    live.wait("hew live: not restarted");
    live.wait("found");
}

#[test]
fn an_edit_outside_a_function_applies() {
    let app = r#"import one;
import two;
import one as chosen;

fn name() -> string {
    chosen.name()
}

fn page() -> string {
    include_str!("page.txt")
}

fn main() {
    loop {
        println(f"{name()} {page()}");
        sleep(20ms);
    }
}
"#;
    let mut live = Live::start(
        &[
            ("app.hew", app),
            ("one.hew", "pub fn name() -> string { \"one\" }\n"),
            ("two.hew", "pub fn name() -> string { \"two\" }\n"),
            ("page.txt", "first"),
        ],
        &[],
    );
    live.wait("one first");
    live.edit("page.txt", "first", "second");
    live.wait("hew live: applied page.txt in");
    live.wait("one second");
    live.edit("app.hew", "import one as chosen", "import two as chosen");
    live.wait("hew live: applied the imports in");
    live.wait("two second");
}

#[test]
fn a_file_written_in_place_applies() {
    let mut live = Live::start(&[("app.hew", COUNTER)], &[]);
    live.wait("first ");
    let source = COUNTER.replace("\"first\"", "\"second\"");
    std::fs::write(live.path("app.hew"), source).expect("save edit");
    live.wait("second ");
}

#[test]
fn a_save_beside_new_files_applies() {
    let mut live = Live::start(&[("app.hew", COUNTER)], &[]);
    live.wait("first ");
    for name in ["a.txt", "b.txt", "z.txt"] {
        std::fs::write(live.path(name), "notes").expect("write notes");
    }
    std::fs::create_dir(live.path("aside")).expect("create directory");
    live.edit("app.hew", "\"first\"", "\"second\"");
    live.wait("second ");
}

#[test]
fn a_missing_module_applies_once_it_is_there() {
    let mut live = Live::start(
        &[(
            "app.hew",
            "import text;\n\nfn main() {\n    println(text.word());\n}\n",
        )],
        &[],
    );
    live.wait("hew live: waiting for a change that compiles");
    std::fs::write(
        live.path("text.hew"),
        "pub fn word() -> string {\n    \"found\"\n}\n",
    )
    .expect("write module");
    live.wait("found");
}

#[test]
fn a_report_request_leaves_the_program_taking_changes() {
    let mut live = Live::start(&[("app.hew", COUNTER)], &[]);
    live.wait("first ");
    live.signal(libc::SIGQUIT);
    live.wait("first ");
    live.edit("app.hew", "\"first\"", "\"second\"");
    live.wait("hew live: applied label in");
    live.wait("second ");
}

#[test]
fn an_edit_to_a_generator_input_applies() {
    let manifest = r#"[package]
name = "app"
version = "0.1.0"
[[generate]]
name = "text"
run = "tools/text.hew"
inputs = ["data/*.txt"]
outputs = "out"
"#;
    let generator = r#"import std.fs;

fn main() {
    let text = match fs.read("data/b.txt") {
        .Ok(text) => text,
        .Err(_) => fs.read("data/a.txt").expect("declared input"),
    };
    let header = "// @generated by hew generate (text) from data/*.txt; do not edit\n";
    fs.write("out/text.hew", header + "pub fn text() -> string { \"" + text + "\" }\n").expect("output");
}
"#;
    let app = "import out.text;\nfn main() { loop { println(text.text()); sleep(20ms); } }\n";
    let mut live = Live::start(
        &[
            ("app.hew", app),
            ("hew.toml", manifest),
            ("data/a.txt", "first"),
            ("tools/text.hew", generator),
        ],
        &[],
    );
    live.wait("first");
    live.edit("data/a.txt", "first", "second");
    live.wait("hew live: applied text in");
    live.wait("second");
    std::fs::write(live.path("data/b.txt"), "third").expect("add an input");
    live.wait("third");
}

#[test]
fn a_directory_that_comes_back_is_watched() {
    let app = "import util.render;\nfn main() { loop { println(render.page()); sleep(20ms); } }\n";
    let render = |text: &str| format!("pub fn page() -> string {{ \"{text}\" }}\n");
    let mut live = Live::start(
        &[("app.hew", app), ("util/render.hew", &render("first"))],
        &[],
    );
    live.wait("first");
    std::fs::remove_dir_all(live.path("util")).expect("remove the module");
    live.wait("hew live: not applied");
    std::fs::create_dir(live.path("util")).expect("create the directory");
    std::fs::write(live.path("util/render.hew"), render("second")).expect("write the module");
    live.wait("hew live: applied page in");
    live.wait("second");
    live.edit("util/render.hew", "second", "third");
    live.wait("third");
}

#[test]
fn an_actor_written_by_a_macro_takes_edits() {
    let app = r#"macro counter {
    ($start:expr) => items {
        actor Hidden {
            var count: i64 = $start;
            receive fn next() -> i64 {
                count = count + 1;
                count
            }
        }
    }
}

counter!(0)
counter!(1000)

fn label() -> string { "v0" }

fn main() {
    loop {
        println(label());
        sleep(20ms);
    }
}
"#;
    let mut live = Live::start(&[("app.hew", app)], &[]);
    live.wait("v0");
    live.edit("app.hew", "v0", "v1");
    live.wait("hew live: applied label in");
    live.wait("v1");
}

#[test]
fn an_edit_may_start_the_first_node() {
    let app = r#"fn boot() -> string {
    "no node"
}

fn main() {
    println(boot());
    loop {
        println(boot());
        sleep(20ms);
    }
}
"#;
    let start = r#"let started = Node.start(NodeConfig {
        listen: ["tcp://127.0.0.1:0"], key: "node.key", cluster: "", seeds: [],
    });
    Node.shutdown();
    match started {
        .Ok(_) => "node ran",
        .Err(error) => f"node failed: {error}",
    }"#;
    let mut live = Live::start(&[("app.hew", app)], &[]);
    live.wait("no node");
    live.edit("app.hew", "\"no node\"", start);
    live.wait("hew live: applied boot in");
    assert!(live.wait("node ").contains("node ran"), "{:?}", live.seen);
}

#[test]
fn what_a_program_started_ends_with_it() {
    let app = r#"import std.process;

fn main() {
    let helper = process.start(process.Command {
        program: "sleep", args: ["300"],
        stdin: process.Stdio.Null, stdout: process.Stdio.Null, stderr: process.Stdio.Null,
    }).expect("start a helper");
    println(f"helper {helper.id()}");
    exit(3);
}
"#;
    let mut live = Live::start(&[("app.hew", app)], &[]);
    let helper = count(&live.wait_for_end("helper "));
    let helper = libc::pid_t::try_from(helper).expect("a process identifier");
    // Whoever adopted the killed process may take a moment to reap it.
    let limit = Instant::now() + LIMIT;
    // SAFETY: signal 0 only asks whether the process exists.
    while unsafe { libc::kill(helper, 0) } == 0 && !is_zombie(helper) {
        assert!(Instant::now() < limit, "{helper} still runs");
        std::thread::sleep(Duration::from_millis(10));
    }
}

/// A stored value is released the way it was when it was stored.
#[test]
fn a_type_that_loses_its_close_waits_for_a_restart() {
    let close = r#"impl Ticket {
    fn close(consume self) {
        println(f"closed {self.id}");
    }
}
"#;
    let source = format!(
        r#"#[resource]
type Ticket {{
    id: i64;
}}

{close}
actor Desk {{
    var held: HashMap<string, Ticket> = HashMap.new();
    var next: i64 = 0;

    receive fn swap() -> i64 {{
        next = next + 1;
        held.insert("only", Ticket {{ id: next }});
        next
    }}
}}

fn main() {{
    let desk = spawn Desk;
    loop {{
        if let .Ok(id) = desk.swap() {{
            println(f"swapped {{id}}");
        }}
        sleep(20ms);
    }}
}}
"#
    );
    let mut live = Live::start(&[("app.hew", &source)], &[]);
    live.wait("closed 1");

    // Another body for the same `close` applies to the values already held.
    live.edit("app.hew", "closed {self.id}", "shut {self.id}");
    live.wait("hew live: applied Ticket.close in");
    live.wait("shut ");

    let plain = source.replace("#[resource]\n", "").replace(close, "");
    std::fs::write(live.path("app.hew"), plain).expect("save edit");
    live.wait("hew live: not applied, because the data Desk holds changed");
    live.wait("shut ");
    live.enter("r");
    live.wait("hew live: running app.hew");
    live.wait("swapped 2");
}

#[test]
fn an_edit_to_how_a_map_finds_its_keys_waits_for_a_restart() {
    let source = r#"type Key {
    row: i64;
    column: i64;
}

type Other {
    n: i64;
}

fn bucket(n: i64) -> i64 {
    n
}

impl Eq for Key {
    fn eq(self, other: Self) -> bool {
        self.row == other.row && self.column == other.column
    }
}

impl Hash for Key {
    fn hash(self) -> i64 {
        bucket(self.row) + self.salt()
    }
}

trait Salted {
    fn salt(self) -> i64 {
        3
    }
}

impl Salted for Key {}

impl Eq for Other {
    fn eq(self, other: Self) -> bool {
        self.n == other.n
    }
}

actor Board {
    var cells: HashMap<Key, i64> = HashMap.new();

    init() {
        for row in 0..100 {
            cells.insert(Key { row: row, column: 0 }, row);
        }
    }

    receive fn found() -> i64 {
        var count = 0;
        for row in 0..100 {
            if cells.contains_key(Key { row: row, column: 0 }) {
                count = count + 1;
            }
        }
        count
    }
}

fn main() {
    let board = spawn Board;
    loop {
        if let .Ok(count) = board.found() {
            let same = Other { n: 1 } == Other { n: 2 };
            println(f"found {count} {same}");
        }
        sleep(20ms);
    }
}
"#;
    let mut live = Live::start(&[("app.hew", source)], &[]);
    live.wait("found 100 false");

    // No map has an `Other` as its key.
    live.edit("app.hew", "self.n == other.n", "self.n < other.n");
    live.wait("hew live: applied Other.eq in");
    live.wait("found 100 true");

    // A function that `hash` calls decides as much as `hash` itself.
    live.edit("app.hew", "    n\n}", "    n * 31 + 7\n}");
    live.wait("hew live: not applied, because bucket, which maps and sets find keys by, changed");
    live.wait("found 100 true");

    // So does a trait's default method.
    let salted = source.replace("        3\n", "        4\n");
    std::fs::write(live.path("app.hew"), salted).expect("save edit");
    live.wait("salt, which maps and sets find keys by, changed");
    live.wait("found 100 true");

    let derived = source.split("impl Eq for Key").next().unwrap().to_owned()
        + &source[source.find("impl Eq for Other").unwrap()..];
    std::fs::write(live.path("app.hew"), derived).expect("save edit");
    live.wait("Key.hash, which maps and sets find keys by, changed");
    live.enter("r");
    live.wait("hew live: running app.hew");
    live.wait("found 100 false");
}

/// The `close` of a field runs either way, so only the type's own is missed.
#[test]
fn a_type_that_loses_its_close_but_not_its_fields_waits_for_a_restart() {
    let close = r#"impl Folder {
    fn close(consume self) {
        println("folder closed");
    }
}
"#;
    let source = format!(
        r#"#[resource]
type Ticket {{
    id: i64;
}}

impl Ticket {{
    fn close(consume self) {{
        println(f"ticket {{self.id}} closed");
    }}
}}

#[resource]
type Folder {{
    ticket: Ticket;
}}

{close}
actor Desk {{
    var held: Vec<Folder> = Vec.new();
    var next: i64 = 0;

    receive fn swap() {{
        next = next + 1;
        held.clear();
        held.push(Folder {{ ticket: Ticket {{ id: next }} }});
    }}
}}

fn main() {{
    let desk = spawn Desk;
    loop {{
        let _ = desk.swap();
        sleep(20ms);
    }}
}}
"#
    );
    let mut live = Live::start(&[("app.hew", &source)], &[]);
    live.wait("folder closed");
    live.wait("ticket ");

    let plain = source
        .replace("#[resource]\ntype Folder", "type Folder")
        .replace(close, "");
    std::fs::write(live.path("app.hew"), plain).expect("save edit");
    live.wait("hew live: not applied, because the data Desk holds changed");
    live.wait("folder closed");
}

#[test]
fn a_metadata_key_of_another_type_waits_for_a_restart() {
    let app = r#"const TENANT: MetaKey<i64> = MetaKey.new();

actor Store {
    #[intercept]
    fn guard(call: Call<Self>) -> Outcome<Self> {
        if let .Some(id) = call.meta(TENANT) {
            println(f"tenant {id}");
        }
        call.proceed()
    }

    receive fn read() -> i64 { 42 }
}

fn ask(store: Store) {
    let _ = with (TENANT: 7) { store.read() };
}

fn main() {
    let store = spawn Store;
    loop {
        ask(store);
        sleep(20ms);
    }
}
"#;
    let mut live = Live::start(&[("app.hew", app)], &[]);
    live.wait("tenant 7");
    let edited = app
        .replace("MetaKey<i64>", "MetaKey<string>")
        .replace("TENANT: 7", "TENANT: \"seven\"");
    std::fs::write(live.path("app.hew"), edited).expect("save edit");
    live.wait("hew live: not applied, because a metadata key now carries another type");
    live.wait("tenant 7");
    live.enter("r");
    live.wait("tenant seven");
}

#[test]
fn an_import_that_names_another_type_does_not_fit() {
    let app = r#"import one as shop;

actor Holder {
    let point: shop.Point;
    receive fn show() -> string { f"{point.x} {point.y}" }
}

fn main() {
    let holder = spawn Holder { point: shop.Point { x: 1, y: 2 } };
    loop {
        if let .Ok(text) = holder.show() {
            println(f"holds {text}");
        }
        sleep(20ms);
    }
}
"#;
    let mut live = Live::start(
        &[
            ("app.hew", app),
            ("one.hew", "pub type Point { x: i64; y: i64; }\n"),
            ("two.hew", "pub type Point { y: i64; x: i64; }\n"),
        ],
        &[],
    );
    live.wait("holds 1 2");
    live.edit("app.hew", "import one", "import two");
    live.wait("hew live: not applied, because the data Holder holds changed");
    live.wait("holds 1 2");
}

#[test]
fn an_edit_to_a_default_method_applies() {
    let app = r#"trait Named {
    fn title(self) -> string { "first title" }
}

type Page { n: i64; }

impl Named for Page {}

fn main() {
    let page = Page { n: 1 };
    loop {
        println(page.title());
        sleep(20ms);
    }
}
"#;
    let mut live = Live::start(&[("app.hew", app)], &[]);
    live.wait("first title");
    live.edit("app.hew", "first title", "second title");
    live.wait("second title");
}

/// An interrupt while a compile waits for its source, which only this test
/// ever supplies.
#[test]
fn an_interrupt_ends_a_compile() {
    let directory = support::tempdir();
    let pipe = directory.path().join("pipe");
    let made = Command::new("mkfifo").arg(&pipe).status().expect("mkfifo");
    assert!(made.success());
    let mut live = Live::start_in(
        directory,
        &[("app.hew", "fn main() {}\n")],
        &["--source-overlay", "app.hew=pipe", "app.hew"],
        &std::env::temp_dir(),
    );
    // This returns once the compile has opened the other end.
    let _held = std::fs::OpenOptions::new()
        .write(true)
        .open(&pipe)
        .expect("open the pipe");
    live.signal(libc::SIGINT);
    let status = live.child.wait().expect("wait for hew live");
    assert_eq!(
        std::os::unix::process::ExitStatusExt::signal(&status),
        Some(libc::SIGINT)
    );
}

#[test]
fn an_edit_to_an_overlaid_source_applies() {
    let mut live = Live::start(
        &[("app.hew", "fn main() {}\n"), ("draft.txt", COUNTER)],
        &["--source-overlay", "app.hew=draft.txt"],
    );
    live.wait("first ");
    live.edit("draft.txt", "\"first\"", "\"second\"");
    live.wait("hew live: applied label in");
    live.wait("second ");
}

#[test]
fn a_long_temporary_directory_works() {
    let directory = support::tempdir();
    let temporary = directory.path().join("t".repeat(120));
    std::fs::create_dir(&temporary).expect("create the temporary directory");
    let mut live = Live::start_in(directory, &[("app.hew", COUNTER)], &["app.hew"], &temporary);
    live.wait("first ");
    live.edit("app.hew", "\"first\"", "\"second\"");
    live.wait("hew live: applied label in");
}

#[test]
fn restart_also_picks_up_an_edited_main() {
    let mut live = Live::start(&[("app.hew", COUNTER)], &["--restart"]);
    live.wait("first ");
    let edited = COUNTER
        .replace("\"first\"", "\"second\"")
        .replace("{label()} ", "{label()} main ");
    std::fs::write(live.path("app.hew"), edited).expect("save edit");
    live.wait("hew live: restarting to pick up main");
    live.wait("second main ");
}

#[test]
fn c_code_that_does_not_compile_is_watched() {
    let app = r#"extern "C" {
    fn app_value() -> i32;
}

fn value() -> string { f"value {unsafe { app_value() }}" }

fn main() {
    loop {
        println(value());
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
sources = ["value.c"]
"#;
    let mut live = Live::start(
        &[
            ("app.hew", app),
            ("hew.toml", manifest),
            ("value.c", "int app_value(void) { return 1 }\n"),
        ],
        &[],
    );
    live.wait("hew live: waiting for a change that compiles");
    live.edit("value.c", "return 1", "return 1;");
    live.wait("value 1");

    // Only the manifest's `[native]` section is about the C code.
    live.edit("hew.toml", "A package with C code", "Renamed");
    live.edit("app.hew", "\"value {", "\"edited {");
    live.wait("hew live: applied value in");
    live.wait("edited 1");
}

#[test]
fn an_undeclared_generator_template_is_watched() {
    let manifest = r#"[package]
name = "app"
version = "0.1.0"
[[generate]]
name = "text"
run = "tools/text.hew"
outputs = "out"
"#;
    let generator = r#"import std.fs;

fn main() {
    let text = fs.read("tools/text.txt").expect("template");
    let header = "// @generated by hew generate (text) from ; do not edit\n";
    fs.write("out/text.hew", header + "pub fn text() -> string { \"" + text + "\" }\n").expect("output");
}
"#;
    let app = "import out.text;\nfn main() { loop { println(text.text()); sleep(20ms); } }\n";
    let mut live = Live::start(
        &[
            ("app.hew", app),
            ("hew.toml", manifest),
            ("tools/text.txt", "first"),
            ("tools/text.hew", generator),
        ],
        &[],
    );
    live.wait("first");
    live.edit("tools/text.txt", "first", "second");
    live.wait("second");
}

#[test]
fn a_workspace_runs_its_only_program() {
    let package = |name: &str, dependencies: &str| {
        format!(
            "[package]\nname = \"{name}\"\nversion = \"0.1.0\"\nedition = \"2026\"\n{dependencies}"
        )
    };
    let app = "import text;\nfn main() { loop { println(text.page()); sleep(20ms); } }\n";
    let mut live = Live::start_in(
        support::tempdir(),
        &[
            ("hew.toml", "[workspace]\nmembers = [\"app\", \"text\"]\n"),
            (
                "app/hew.toml",
                &package("app", "[dependencies]\ntext = { path = \"../text\" }\n"),
            ),
            ("app/main.hew", app),
            ("text/hew.toml", &package("text", "")),
            ("text/text.hew", "pub fn page() -> string { \"first\" }\n"),
        ],
        &[],
        &std::env::temp_dir(),
    );
    live.wait("first");
    live.edit("text/text.hew", "first", "second");
    live.wait("hew live: applied page in");
    live.wait("second");
}

/// Whether the process has ended and only waits for its parent.
fn is_zombie(process: libc::pid_t) -> bool {
    let state = Command::new("ps")
        .args(["-o", "state=", "-p", &process.to_string()])
        .output()
        .expect("run ps");
    String::from_utf8_lossy(&state.stdout)
        .trim()
        .starts_with('Z')
}
