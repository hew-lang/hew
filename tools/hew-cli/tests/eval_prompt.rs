//! The `hew eval` prompt: values, actors and definitions kept across lines, and
//! what a failing line leaves behind.

#![cfg(any(target_os = "linux", target_os = "macos", windows))]

mod support;
#[cfg(unix)]
#[path = "eval_prompt/terminal_unix.rs"]
mod terminal_unix;
#[cfg(windows)]
#[path = "eval_prompt/terminal_windows.rs"]
mod terminal_windows;

use std::io::Write;
use std::path::Path;
use std::process::{Command, Stdio};
use std::time::{Duration, Instant};

use support::hew_binary;

#[cfg(unix)]
use terminal_unix as terminal;
#[cfg(windows)]
use terminal_windows as terminal;

/// Type `input` at a prompt in `directory`; returns its output and errors.
fn prompt(directory: &Path, args: &[&str], input: &str) -> (String, String) {
    let (_, stdout, stderr) = prompt_status(directory, args, input);
    (stdout, stderr)
}

/// As `prompt`, with the exit status, which is 1 when a line failed.
fn prompt_status(directory: &Path, args: &[&str], input: &str) -> (i32, String, String) {
    let mut process = Command::new(hew_binary())
        .arg("eval")
        .args(args)
        .current_dir(directory)
        .stdin(Stdio::piped())
        .stdout(Stdio::piped())
        .stderr(Stdio::piped())
        .spawn()
        .unwrap();
    process
        .stdin
        .take()
        .unwrap()
        .write_all(input.as_bytes())
        .unwrap();
    let output = process.wait_with_output().unwrap();
    let stderr = String::from_utf8(output.stderr).unwrap();
    let status = output.status.code().expect("the prompt exits by itself");
    assert!(status <= 1, "{stderr}");
    (status, String::from_utf8(output.stdout).unwrap(), stderr)
}

#[test]
fn piped_input_exits_1_when_a_line_failed() {
    let project = tempfile::tempdir().unwrap();
    let run = |input| prompt_status(project.path(), &[], input);
    assert_eq!(run("let x = 20\nx + 1\n").0, 0);
    for failing in [
        "x + 1\n40 + 2\n",
        "panic(\"stop\")\n40 + 2\n",
        ":nope\n40 + 2\n",
    ] {
        let (status, stdout, stderr) = run(failing);
        assert_eq!((status, stdout.as_str()), (1, "42\n"), "{stderr}");
    }
}

#[test]
fn keeps_actors_and_values_across_lines_and_failures() {
    let project = tempfile::tempdir().unwrap();
    std::fs::write(
        project.path().join("helpers.hew"),
        "fn loaded_value() -> i64 { 9 }\n",
    )
    .unwrap();
    let (stdout, stderr) = prompt(
        project.path(),
        &[],
        r#"
:load helpers.hew
loaded_value()
actor Counter { var value: i64 = 40; receive fn next() -> i64 { value += 1; value } }
let counter = spawn Counter;
counter.next().expect("counter")
counter.next().expect("counter")
var count: i64 = 40;
count += 2; panic("stop");
count
let letters = "a";
letters[4]
letters
unknown_name
:type count
stop(counter); stopped(counter);
:clear
:session
var count: i64 = 7;
count
"#,
    );
    assert_eq!(
        stdout,
        "Loaded helpers.hew: 1 definition.\n9\n41\n42\n42\na\ni64\n\
         Cleared 2 definitions and 3 values.\nNothing defined yet.\n7\n",
        "{stderr}"
    );
    assert!(stderr.contains("stop"), "{stderr}");
    assert!(stderr.contains("IndexOutOfBounds (205)"), "{stderr}");
    assert!(
        stderr
            .contains("<repl>:1:1: error[E_UNDEFINED_VARIABLE]: undefined variable `unknown_name`"),
        "{stderr}"
    );
}

#[test]
fn service_edits_preserve_state_and_reject_invalid_replacements() {
    let project = Path::new(env!("CARGO_MANIFEST_DIR")).join("../../examples/services");
    let (stdout, stderr) = prompt(
        &project,
        &[],
        r#"
import breaker;
let service = spawn breaker.BackendService;
let circuit = spawn breaker.CircuitBreaker { backend: service.backend };
fn issue(circuit: breaker.CircuitBreaker, id: i64) -> i64 { circuit.request(id).expect("breaker").expect("backend") }
issue(circuit, 1)
fn issue(circuit: breaker.CircuitBreaker, id: i64) -> i64 { circuit.request(id).expect("breaker").expect("backend") + 1 }
issue(circuit, 2)
fn issue(circuit: breaker.CircuitBreaker, id: i64) -> i64 { "invalid replacement" }
(issue(circuit, 3), circuit.accepted_count().expect("count"))
service.backend.set_healthy(false).expect("backend");
circuit.request(4).expect("breaker").is_err()
service.backend.set_healthy(true).expect("backend");
(issue(circuit, 5), circuit.accepted_count().expect("count"))
stop(circuit); stopped(circuit); stop(service); stopped(service);
"#,
    );
    assert_eq!(stdout, "10\n21\n(31, 3)\ntrue\n(51, 4)\n", "{stderr}");
}

#[test]
fn replacements_preserve_helper_closure_generator_and_impl_scope() {
    let (stdout, stderr) = prompt(
        Path::new("."),
        &[],
        r"
fn base() -> i64 { 40 }
macro constant { ($name:ident) => items { fn $name() -> i64 { 42 } } }
constant!(from_constant)
from_constant()
macro based { ($name:ident) => items { fn $name() -> i64 { base() + 2 } } } based!(from_same_input)
based!(from_separate_input)
fn saved() -> i64 { base() + 2 }
let previous = || base();
fn base() -> i64 { 100 }
(saved(), previous(), base(), from_same_input(), from_separate_input())
based!(after_shadow)
after_shadow()
type Number { value: i64; }
impl Number { fn read(self) -> i64 { self.value } }
let number = Number { value: 7 };
number.read()
fn make_values() -> Generator<i64, ()> { gen { yield saved(); } }
let values = make_values();
fn make_values() -> Generator<i64, ()> { gen { yield 100; } }
let alias = values;
for value in alias { println(value); }
",
    );
    assert!(stderr.is_empty(), "{stderr}");
    assert_eq!(stdout, "42\n(42, 40, 100, 42, 42)\n42\n7\n42\n");
}

#[test]
fn every_kind_of_value_prints_and_stays() {
    let (stdout, stderr) = prompt(
        Path::new("."),
        &[],
        r#"
type Point { x: i64; label: string; }
actor Counter { receive fn next() -> i64 { 1 } }
let point = Point { x: 1, label: "a" }
point
[1, 2, 3].map(|n| n * 2)
(1, true)
let counter = spawn Counter
counter
|n: i64| n + 1
fn two() -> i64 { 2 }
two
two()
point.label
let moved = point
moved.x
point
:session
"#,
    );
    assert_eq!(
        stdout,
        "Point { x: 1, label: a }\n[2, 4, 6]\n(1, true)\n<Counter>\n<fn[clone, send](i64) -> i64>\n<fn[clone, send]() -> i64>\n2\na\n1\n\
         Point { x: 1, label: a }\ntype Point\nactor Counter\nfn two() -> i64\nlet counter: Counter\n\
         let moved: Point\nlet point: Point\n",
        "{stderr}"
    );
    assert!(!stdout.contains("__hew"), "{stdout}");
}

#[test]
fn a_name_without_a_value_says_why() {
    let (stdout, stderr) = prompt(
        Path::new("."),
        &[],
        r#"
fn deep(n: i64) -> i64 { deep(n + 1) + 1 }
let kept = 1;
deep(0)
kept
let early: i64 = panic("no value");
early
fn finish(consume generator: Generator<i64, ()>) { for value in generator { println(value); } }
let numbers = gen { yield 1; yield 2; }
finish(numbers)
numbers
"#,
    );
    assert_eq!(stdout, "1\n1\n2\n", "{stderr}");
    assert!(stderr.contains("StackOverflow"), "{stderr}");
    assert!(
        stderr.contains("`early` has no value any more: the line that defines it failed first"),
        "{stderr}"
    );
    assert!(
        stderr.contains("`numbers` has no value any more: an earlier line moved it"),
        "{stderr}"
    );
}

#[test]
fn a_line_that_ends_the_program_keeps_the_definitions() {
    let (stdout, stderr) = prompt(
        Path::new("."),
        &["--timeout", "20s"],
        r"
fn twice(n: i64) -> i64 { n * 2 }
let kept = 4;
exit(3);
twice(5)
kept
",
    );
    assert_eq!(stdout, "10\n", "{stderr}");
    assert!(
        stderr.contains(
            "the program exited with status 3\n  \
             = note: values it held are gone: `kept`; definitions are kept"
        ),
        "{stderr}"
    );
    assert!(
        stderr.contains("`kept` has no value any more: the program holding it ended"),
        "{stderr}"
    );
}

#[test]
fn a_timeout_ends_one_line() {
    let (stdout, stderr) = prompt(
        Path::new("."),
        &["--timeout", "2s"],
        "let kept = 1;\nsleep(1h);\n2 + 2\n",
    );
    assert_eq!(stdout, "4\n", "{stderr}");
    assert!(stderr.contains("evaluation timed out after 2s"), "{stderr}");
}

#[test]
fn a_line_imports_what_the_package_and_loaded_files_can() {
    let package = tempfile::tempdir().unwrap();
    let write = |path: &str, text: &str| {
        let path = package.path().join(path);
        std::fs::create_dir_all(path.parent().unwrap()).unwrap();
        std::fs::write(path, text).unwrap();
    };
    write(
        "hew.toml",
        "[package]\nname = \"rooms\"\nversion = \"0.1.0\"\nmain = \"src/main.hew\"\n",
    );
    write(
        "src/main.hew",
        "import shapes;\nfn main() { println(shapes.area(3)); }\n",
    );
    write(
        "src/shapes.hew",
        "pub fn area(side: i64) -> i64 { side * side }\n",
    );
    write(
        "tools/report.hew",
        "import wording;\nfn title() -> string { wording.title() }\ntitle()\n",
    );
    write(
        "tools/wording.hew",
        "pub fn title() -> string { \"Rooms\" }\n",
    );
    let (stdout, stderr) = prompt(
        package.path(),
        &[],
        "import shapes; shapes.area(4)\n\
         :load src/main.hew\n\
         main()\n\
         :load tools/report.hew\n\
         f\"{title()} {shapes.area(5)}\"\n",
    );
    assert_eq!(
        stdout,
        "16\n\
         Loaded src/main.hew: 2 definitions.\n\
         Its `main` has not run; type `main()` to run it.\n\
         9\n\
         Rooms\n\
         Loaded tools/report.hew: 2 definitions.\n\
         Rooms 25\n",
        "{stderr}"
    );
}

#[test]
fn a_machine_steps_and_an_actor_crash_names_its_handler() {
    let (stdout, stderr) = prompt(
        Path::new("."),
        &[],
        r#"
machine Light { events { Tick; } state Red; state Green; on Tick: Red => Green; on Tick: Green => Red; }
var light = Light.Red;
let _ = light.step(.Tick);
light
:type light.step(.Tick)
actor Bomb { receive fn go() { panic("boom"); } receive fn ready() -> bool { true } }
let bomb = spawn Bomb;
let _ = bomb.go();
bomb.ready().is_err()
#[resource] type Door { id: i64; }
"#,
    );
    assert_eq!(
        stdout, "Green\nResult<LightStep, MachineStepError>\ntrue\n",
        "{stderr}"
    );
    assert!(
        stderr.contains("in actor Bomb#1 handler Bomb.go"),
        "{stderr}"
    );
    assert!(
        stderr.contains("help: end the type's line with its `impl`"),
        "{stderr}"
    );
}

#[test]
fn native_code_runs_in_a_script_and_is_refused_at_the_prompt() {
    let package = tempfile::tempdir().unwrap();
    let write = |path: &str, text: &str| std::fs::write(package.path().join(path), text).unwrap();
    write(
        "hew.toml",
        "[package]\nname = \"tones\"\nversion = \"0.1.0\"\n[native]\nsources = [\"tone.c\"]\n",
    );
    write("tone.c", "int tone_twice(int n) { return 2 * n; }\n");
    write(
        "tone.hew",
        "extern \"C\" { fn tone_twice(n: i32) -> i32; }\n\
         pub fn twice(n: i32) -> i32 { unsafe { tone_twice(n) } }\n",
    );
    let script = Command::new(hew_binary())
        .args(["eval", "import tone; tone.twice(21)"])
        .current_dir(package.path())
        .output()
        .unwrap();
    assert_eq!(
        String::from_utf8_lossy(&script.stdout),
        "42\n",
        "{}",
        String::from_utf8_lossy(&script.stderr)
    );
    let (stdout, stderr) = prompt(
        package.path(),
        &[],
        "import tone;\ntone.twice(21)\n1 + 1\n[1][3]\n",
    );
    assert_eq!(stdout, "2\n", "{stderr}");
    assert!(
        stderr.contains("the prompt cannot load the [native] code of package `tones`"),
        "{stderr}"
    );
    assert!(stderr.contains("while running `[1][3]`"), "{stderr}");
}

#[test]
fn a_warning_is_shown_once() {
    let project = tempfile::tempdir().unwrap();
    let warned = "fn first() -> i64 { while true { return 3; } 0 }\n";
    std::fs::write(project.path().join("loops.hew"), format!("pub {warned}")).unwrap();
    let (stdout, stderr) = prompt(
        project.path(),
        &[],
        &format!("{warned}1 + 1\nunknown_name\nimport loops;\nfirst() + loops.first()\n"),
    );
    assert_eq!(stdout, "2\n6\n", "{stderr}");
    assert_eq!(stderr.matches("warning: ").count(), 2, "{stderr}");
    assert!(stderr.contains("unknown_name"), "{stderr}");
}

#[test]
fn an_edited_import_is_used_after_clear() {
    let project = tempfile::tempdir().unwrap();
    std::fs::write(
        project.path().join("rates.hew"),
        "pub fn rate() -> i64 { 5 }\n",
    )
    .unwrap();
    let (stdout, stderr) = prompt(
        project.path(),
        &[],
        r#"
import std.fs;
import rates;
rates.rate()
fs.write("rates.hew", "// Doubled.\npub fn rate() -> i64 { 10 }\n").expect("write")
rates.rate()
rates.rate() + 1
:clear
import rates;
rates.rate()
"#,
    );
    assert_eq!(
        stdout, "5\n5\n6\nCleared 2 definitions and 0 values.\n10\n",
        "{stderr}"
    );
    assert_eq!(
        stderr,
        "note: `rates.hew` changed after it was imported; \
         this prompt uses the earlier text until `:clear`\n"
    );
}

/// A `hew eval` that owns a terminal, as one a person started does.
struct Terminal {
    device: terminal::Device,
    shown: String,
}

impl Terminal {
    fn open(directory: &Path) -> Self {
        Self {
            device: terminal::Device::open(&hew_binary(), directory),
            shown: String::new(),
        }
    }

    fn type_keys(&mut self, keys: &str) {
        self.device.write(keys.as_bytes());
    }

    /// Wait until `text` is on the screen, and forget what came before it.
    fn wait_for(&mut self, text: &str) {
        let deadline = Instant::now() + Duration::from_mins(1);
        loop {
            if let Some(at) = self.shown.find(text) {
                self.shown.drain(..at + text.len());
                return;
            }
            let bytes = self.device.read(Duration::from_secs(1));
            self.shown.push_str(&String::from_utf8_lossy(&bytes));
            assert!(
                (!bytes.is_empty() || self.device.runs()) && Instant::now() < deadline,
                "no {text:?} in {:?}",
                self.shown
            );
        }
    }
}

#[test]
fn ctrl_c_stops_the_line_and_keeps_the_prompt() {
    let directory = tempfile::tempdir().unwrap();
    let mut terminal = Terminal::open(directory.path());
    terminal.wait_for("hew>");
    // A result on the screen tells the next prompt from a redrawn one.
    terminal.type_keys("let held = 1000; println(held + 345);\r");
    terminal.wait_for("1345");
    terminal.wait_for("hew>");

    // At an empty prompt it stops nothing and loses nothing.
    terminal.type_keys("\x03");
    terminal.wait_for("hew>");
    terminal.type_keys("held + 234\r");
    terminal.wait_for("1234");
    terminal.wait_for("hew>");

    // The sum shows that the line is running.
    terminal.type_keys("println(held + 4321); sleep(1h);\r");
    terminal.wait_for("5321");
    terminal.type_keys("\x03");
    terminal.wait_for("values it held are gone: `held`");
    terminal.wait_for("hew>");
    terminal.type_keys("6000 + 789\r");
    terminal.wait_for("6789");
}

#[cfg(unix)]
#[test]
fn an_unwritable_tmpdir_ends_the_prompt_with_an_error() {
    use std::os::unix::fs::PermissionsExt as _;

    let run = |tmpdir: &Path| {
        let mut child = Command::new(hew_binary())
            .arg("eval")
            .env("TMPDIR", tmpdir)
            .stdin(Stdio::piped())
            .stdout(Stdio::piped())
            .stderr(Stdio::piped())
            .spawn()
            .unwrap();
        child.stdin.take().unwrap().write_all(b":quit\n").unwrap();
        child.wait_with_output().unwrap()
    };

    // A regular file as TMPDIR fails directory creation even when running as root.
    let scratch = tempfile::tempdir().unwrap();
    let not_a_dir = scratch.path().join("not-a-dir");
    std::fs::write(&not_a_dir, "").unwrap();
    let output = run(&not_a_dir);
    let stderr = String::from_utf8_lossy(&output.stderr);
    assert!(!output.status.success(), "stderr: {stderr}");
    assert!(
        stderr.contains("cannot create a temporary directory"),
        "stderr: {stderr}"
    );
    assert!(
        !stderr.contains("warning: this prompt cannot keep values"),
        "must not fall back to Engine::Fresh on a TMPDIR failure: {stderr}"
    );

    // An unwritable directory also fails fast without falling back (skip as root).
    let blocked = scratch.path().join("blocked");
    std::fs::create_dir(&blocked).unwrap();
    let locked = std::fs::Permissions::from_mode(0o500);
    let open = std::fs::Permissions::from_mode(0o700);
    std::fs::set_permissions(&blocked, locked).unwrap();
    if std::fs::create_dir(blocked.join("probe")).is_ok() {
        // Running as a user the mode does not bind (root): skip mode check.
        std::fs::set_permissions(&blocked, open).unwrap();
        return;
    }
    let output = run(&blocked);
    std::fs::set_permissions(&blocked, open).unwrap();
    let stderr = String::from_utf8_lossy(&output.stderr);
    assert!(!output.status.success(), "stderr: {stderr}");
    assert!(
        stderr.contains("cannot create a temporary directory"),
        "stderr: {stderr}"
    );
    assert!(
        !stderr.contains("warning: this prompt cannot keep values"),
        "must not fall back to Engine::Fresh on a TMPDIR failure: {stderr}"
    );
}
