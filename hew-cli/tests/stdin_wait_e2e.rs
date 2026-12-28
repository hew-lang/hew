//! Standard input is a waiting call: a silent stdin leaves the scheduler free,
//! a deadline cancels a read without losing input, and partial lines and end
//! of input arrive as written. Each program runs natively at O0 and O2 with a
//! stdin pipe this test holds open. Input that must arrive after something
//! happened waits for the line the program prints when it does, never for a
//! guessed delay: a slow process start would otherwise reorder the two.

mod support;

use std::io::{BufRead, BufReader, Read, Write};
use std::path::{Path, PathBuf};
use std::process::{Child, Command, Stdio};
use std::sync::mpsc;
use std::time::{Duration, Instant};

use support::{hew_binary, repo_root, require_codegen};

const TICKER: &str = r#"
import std.io;

fn reader() -> string {
    io.read_line().expect("standard I/O") ?? "eof"
}

fn ticks() -> i64 {
    let start = instant.now();
    for _ in 0..20 {
        sleep(20ms);
    }
    println("ticks done");
    start.elapsed().millis()
}

fn main() {
    var elapsed = 0;
    var got = "";
    scope {
        let t = fork ticks();
        let r = fork reader();
        elapsed = await t;
        got = await r;
    };
    println(f"ticks {elapsed}");
    println(f"reader {got}");
}
"#;

const WITHIN: &str = r#"
import std.io;

fn main() {
    let start = instant.now();
    let first = scope within 200ms {
        io.read_line().expect("standard I/O")
    } handle failure {
        println("deadline passed");
        .Some("deadline")
    };
    println(f"elapsed {start.elapsed().millis()}");
    println(first ?? "eof");
    println(io.read_line().expect("standard I/O") ?? "eof");
}
"#;

const LINES: &str = r#"
import std.io;

fn main() {
    var reading = true;
    while reading {
        match io.read_line().expect("standard I/O") {
            .Some(line) => println(f"[{line}]"),
            .None => {
                reading = false;
            }
        }
    }
    println("end");
    println(io.read_line().expect("standard I/O") ?? "eof again");
}
"#;

const QUEUED: &str = r#"
import std.io;

fn reader() -> string {
    io.read_line().expect("standard I/O") ?? "eof"
}

fn main() {
    var first = "";
    var second = "";
    scope {
        let x = fork reader();
        let y = fork reader();
        first = await x;
        second = await y;
    };
    // Which reader waits first is the scheduler's choice.
    if second < first {
        println(f"{second} {first}");
    } else {
        println(f"{first} {second}");
    }
    println(f"rest [{io.read_all().expect("standard I/O")}]");
}
"#;

const TURN: &str = r#"
import std.io;

fn impatient() -> string {
    scope within 100ms {
        io.read_line().expect("standard I/O") ?? "eof"
    } handle failure {
        println("deadline passed");
        "deadline"
    }
}

fn patient() -> string {
    sleep(20ms);
    io.read_line().expect("standard I/O") ?? "eof"
}

fn main() {
    var first = "";
    var second = "";
    scope {
        let x = fork impatient();
        let y = fork patient();
        first = await x;
        second = await y;
    };
    println(f"x {first}");
    println(f"y {second}");
    println(f"after {io.read_line().expect("standard I/O") ?? "eof"}");
}
"#;

const PARTIAL: &str = r#"
import std.io;

fn main() {
    match io.read_line(timeout: 200ms) {
        .Ok(line) => println(f"early {line ?? "eof"}"),
        .Err(error) => {
            println(f"error {error}");
            println("timed out");
        }
    }
    println(f"line [{io.read_line().expect("standard I/O") ?? "eof"}]");
}
"#;

const ENDLESS: &str = r#"
import std.io;

fn main() {
    match io.read_line(timeout: 200ms) {
        .Ok(line) => println(f"early {line ?? "eof"}"),
        .Err(error) => println(f"timed out: {error}"),
    }
    let line = io.read_line().expect("standard I/O") ?? "eof";
    println(f"line of {line.len()} bytes, all x {line.replace("x", "").is_empty()}");
}
"#;

const LONG_LINE: &str = r#"
import std.io;

fn main() {
    match io.read_line(timeout: 5s) {
        .Ok(line) => println(f"{(line ?? "eof").len()}"),
        .Err(error) => println(f"failed {error}"),
    }
    println(io.read_line().expect("standard I/O") ?? "eof");
}
"#;

const READ_ALL: &str = r#"
import std.io;

fn main() {
    match io.read_all(timeout: 200ms) {
        .Ok(all) => println(f"early [{all}]"),
        .Err(error) => {
            println(f"read_all failed: {error}");
            println("timed out");
        }
    }
    println(f"rest [{io.read_all().expect("standard I/O")}]");
}
"#;

#[cfg(unix)]
const FAILING: &str = r#"
import std.io;

fn main() {
    match io.read_line().expect("standard I/O") {
        .Some(line) => println(f"line {line}"),
        .None => println("end of input"),
    }
}
"#;

fn build(dir: &Path, name: &str, source: &str, opt: &str) -> PathBuf {
    let src = dir.join(format!("{name}.hew"));
    std::fs::write(&src, source).expect("write source");
    let out = dir.join(format!("{name}-{opt}"));
    let output = Command::new(hew_binary())
        .current_dir(repo_root())
        .args(["build", "--opt-level", &opt[1..]])
        .arg(&src)
        .arg("-o")
        .arg(&out)
        .output()
        .expect("run hew build");
    assert!(
        output.status.success(),
        "hew build {name} -{opt} failed:\n{}",
        String::from_utf8_lossy(&output.stderr)
    );
    out
}

fn spawn(binary: &Path, workers: Option<&str>, leak_check: bool) -> Child {
    let mut command = Command::new(binary);
    command
        .stdin(Stdio::piped())
        .stdout(Stdio::piped())
        .stderr(Stdio::piped());
    if let Some(workers) = workers {
        command.env("HEW_WORKERS", workers);
    }
    if leak_check {
        command.env("HEW_IO_LEAK_CHECK", "1");
    }
    command.spawn().expect("spawn program")
}

/// When a step's bytes are written: after a pause, or once the program has
/// printed a line.
enum After {
    Pause(u64),
    Printed(&'static str),
}

/// Feed `steps`, close stdin, and return stdout after a successful exit.
/// Each wait, and the exit, must come within ten seconds.
fn drive(mut child: Child, steps: &[(After, &[u8])]) -> String {
    let mut stdin = child.stdin.take().expect("stdin pipe");
    let stdout = child.stdout.take().expect("stdout");
    let (lines, printed) = mpsc::channel();
    let reader = std::thread::spawn(move || {
        let mut all = String::new();
        for line in BufReader::new(stdout).lines() {
            let line = line.expect("read stdout");
            all.push_str(&line);
            all.push('\n');
            let _ = lines.send(line);
        }
        all
    });
    for (after, bytes) in steps {
        match after {
            After::Pause(millis) => std::thread::sleep(Duration::from_millis(*millis)),
            After::Printed(expected) => loop {
                match printed.recv_timeout(Duration::from_secs(10)) {
                    Ok(line) if line == *expected => break,
                    Ok(_) => {}
                    Err(error) => {
                        let _ = child.kill();
                        panic!("program did not print `{expected}`: {error}");
                    }
                }
            },
        }
        stdin.write_all(bytes).expect("write stdin");
        stdin.flush().expect("flush stdin");
    }
    drop(stdin);
    let deadline = Instant::now() + Duration::from_secs(10);
    let status = loop {
        if let Some(status) = child.try_wait().expect("poll child") {
            break status;
        }
        if Instant::now() > deadline {
            let _ = child.kill();
            panic!("program did not exit within ten seconds");
        }
        std::thread::sleep(Duration::from_millis(10));
    };
    let stdout = reader.join().expect("stdout reader");
    let mut stderr = String::new();
    child
        .stderr
        .take()
        .expect("stderr")
        .read_to_string(&mut stderr)
        .expect("read stderr");
    assert!(
        status.success(),
        "exit {status}\nstdout:\n{stdout}\nstderr:\n{stderr}"
    );
    stdout
}

fn field(stdout: &str, key: &str) -> i64 {
    stdout
        .lines()
        .find_map(|line| line.strip_prefix(key)?.trim().parse().ok())
        .unwrap_or_else(|| panic!("no `{key}` in:\n{stdout}"))
}

#[test]
fn silent_stdin_leaves_the_only_worker_free() {
    require_codegen();
    let dir = tempfile::tempdir().expect("tempdir");
    for opt in ["O0", "O2"] {
        let binary = build(dir.path(), "ticker", TICKER, opt);
        // Input arrives only once the twenty 20 ms sleeps have finished. A
        // read that held the only worker would keep them from finishing.
        let stdout = drive(
            spawn(&binary, Some("1"), false),
            &[(After::Printed("ticks done"), b"x\n")],
        );
        assert!(stdout.contains("reader x\n"), "{opt}: {stdout}");
    }
}

#[test]
fn a_deadline_cancels_a_read_and_the_next_read_gets_the_line() {
    require_codegen();
    let dir = tempfile::tempdir().expect("tempdir");
    for opt in ["O0", "O2"] {
        let binary = build(dir.path(), "within", WITHIN, opt);
        let stdout = drive(
            spawn(&binary, None, true),
            &[(After::Printed("deadline passed"), b"late\n")],
        );
        let elapsed = field(&stdout, "elapsed ");
        assert!(elapsed >= 200, "{opt}: {stdout}");
        assert!(stdout.ends_with("deadline\nlate\n"), "{opt}: {stdout}");
    }
}

#[test]
fn partial_lines_join_and_end_of_input_reports_none() {
    require_codegen();
    let dir = tempfile::tempdir().expect("tempdir");
    for opt in ["O0", "O2"] {
        let binary = build(dir.path(), "lines", LINES, opt);
        let stdout = drive(
            spawn(&binary, Some("1"), true),
            &[
                (After::Pause(0), b"abc"),
                (After::Pause(300), b"def\n\ncrlf\r\n"),
                (After::Pause(100), b"tail"),
            ],
        );
        assert_eq!(
            stdout, "[abcdef]\n[]\n[crlf]\n[tail]\nend\neof again\n",
            "{opt}"
        );
    }
}

#[test]
fn concurrent_reads_each_take_one_line() {
    require_codegen();
    let dir = tempfile::tempdir().expect("tempdir");
    for opt in ["O0", "O2"] {
        let binary = build(dir.path(), "queued", QUEUED, opt);
        for workers in [Some("1"), None] {
            // One write holds both lines, so whichever reader comes second
            // takes a buffered line. The output is the same whether or not
            // both were waiting when it arrived.
            let stdout = drive(
                spawn(&binary, workers, true),
                &[(After::Pause(400), b"one\ntwo\nrest\n")],
            );
            assert_eq!(stdout, "one two\nrest [rest\n]\n", "{opt} {workers:?}");
        }
    }
}

#[test]
fn a_cancelled_front_reader_passes_its_turn_to_the_next() {
    require_codegen();
    let dir = tempfile::tempdir().expect("tempdir");
    for opt in ["O0", "O2"] {
        let binary = build(dir.path(), "turn", TURN, opt);
        let stdout = drive(
            spawn(&binary, None, true),
            &[(After::Printed("deadline passed"), b"late\n")],
        );
        assert_eq!(
            stdout, "deadline passed\nx deadline\ny late\nafter eof\n",
            "{opt}"
        );
    }
}

#[test]
fn a_timed_out_read_line_keeps_the_part_of_the_line_it_had() {
    require_codegen();
    let dir = tempfile::tempdir().expect("tempdir");
    for opt in ["O0", "O2"] {
        let binary = build(dir.path(), "partial", PARTIAL, opt);
        let stdout = drive(
            spawn(&binary, None, true),
            &[
                (After::Pause(0), b"part"),
                (After::Printed("timed out"), b"ial\n"),
            ],
        );
        // Input that has gone idle times out with the same platform-neutral
        // error as input that keeps arriving.
        assert_eq!(
            stdout, "error TimedOut(0)\ntimed out\nline [partial]\n",
            "{opt}"
        );
    }
}

#[test]
fn a_line_deadline_holds_while_input_keeps_arriving() {
    require_codegen();
    let dir = tempfile::tempdir().expect("tempdir");
    for opt in ["O0", "O2"] {
        let binary = build(dir.path(), "endless", ENDLESS, opt);
        let mut child = spawn(&binary, Some("1"), true);
        let mut stdin = child.stdin.take().expect("stdin pipe");
        let stdout = child.stdout.take().expect("stdout");
        let (lines, printed) = mpsc::channel();
        std::thread::spawn(move || {
            for line in BufReader::new(stdout).lines() {
                let _ = lines.send(line.expect("read stdout"));
            }
        });
        // Bytes without a newline keep arriving until the program reports its
        // deadline, so the read always has more input ready. A read that kept
        // the worker while input was ready would never report it.
        let started = Instant::now();
        let first = loop {
            if let Ok(line) = printed.try_recv() {
                break line;
            }
            if started.elapsed() > Duration::from_secs(10) {
                let _ = child.kill();
                panic!("{opt}: the read did not end at its deadline");
            }
            stdin.write_all(&[b'x'; 4096]).expect("write stdin");
            std::thread::sleep(Duration::from_millis(2));
        };
        assert_eq!(first, "timed out: TimedOut(0)", "{opt}");
        stdin.write_all(b"\n").expect("write stdin");
        drop(stdin);
        let second = printed
            .recv_timeout(Duration::from_secs(10))
            .expect("the rest of the line");
        assert!(
            second.starts_with("line of ") && second.ends_with(" bytes, all x true"),
            "{opt}: {second}"
        );
        assert!(child.wait().expect("wait").success(), "{opt}");
    }
}

/// A regular file is always readable, so a line longer than one read is
/// read through to its newline without waiting on the reactor, which cannot
/// watch a regular file.
#[test]
fn a_long_line_from_a_file_is_read_whole() {
    require_codegen();
    let dir = tempfile::tempdir().expect("tempdir");
    let input = dir.path().join("input");
    let mut bytes = vec![b'y'; 200_000];
    bytes.extend_from_slice(b"\nend\n");
    std::fs::write(&input, bytes).expect("write input");
    for opt in ["O0", "O2"] {
        let binary = build(dir.path(), "long_line", LONG_LINE, opt);
        let output = Command::new(&binary)
            .stdin(std::fs::File::open(&input).expect("open input"))
            .output()
            .expect("run program");
        assert!(output.status.success(), "{opt}: {output:?}");
        assert_eq!(
            String::from_utf8_lossy(&output.stdout),
            "200000\nend\n",
            "{opt}"
        );
    }
}

#[test]
fn a_timed_out_read_all_returns_what_it_read() {
    require_codegen();
    let dir = tempfile::tempdir().expect("tempdir");
    for opt in ["O0", "O2"] {
        let binary = build(dir.path(), "read_all", READ_ALL, opt);
        // Two lines and part of a third arrive before the deadline, the rest
        // only once the program has reported the timeout.
        let stdout = drive(
            spawn(&binary, None, true),
            &[
                (After::Pause(0), b"one\ntwo\nthr"),
                (After::Printed("timed out"), b"ee\n"),
            ],
        );
        // A deadline is not an OS error: the text is the same on every
        // platform and names no socket.
        assert!(
            stdout.starts_with("read_all failed: TimedOut(0)\ntimed out\n"),
            "{opt}: {stdout}"
        );
        assert!(
            stdout.ends_with("rest [one\ntwo\nthree\n]\n"),
            "{opt}: {stdout}"
        );
    }
}

/// Explicitly expecting a failed read faults instead of reporting EOF: reading a directory as
/// standard input fails with `EISDIR`.
#[cfg(unix)]
#[test]
fn expecting_a_read_error_traps_instead_of_ending_input() {
    require_codegen();
    let dir = tempfile::tempdir().expect("tempdir");
    for opt in ["O0", "O2"] {
        let binary = build(dir.path(), "failing", FAILING, opt);
        let output = Command::new(&binary)
            .stdin(std::fs::File::open(dir.path()).expect("open directory"))
            .output()
            .expect("run program");
        let stderr = String::from_utf8_lossy(&output.stderr);
        assert_eq!(output.status.code(), Some(1), "{opt}: {stderr}");
        assert!(output.stdout.is_empty(), "{opt}: {:?}", output.stdout);
        let eisdir = std::fs::read(dir.path())
            .expect_err("reading a directory fails with EISDIR")
            .raw_os_error()
            .expect("EISDIR raw os error");
        assert!(
            stderr.contains(&format!("standard I/O: OS error({eisdir}): ")),
            "{opt}: {stderr}"
        );
    }
}
