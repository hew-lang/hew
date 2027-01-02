//! Standard input is a waiting call: a silent stdin leaves the scheduler free,
//! a deadline cancels a read without losing input, and partial lines and end
//! of input arrive as written. The programs run natively with a
//! stdin pipe this test holds open. Input that must arrive after something
//! happened waits for the line the program prints when it does, never for a
//! guessed delay: a slow process start would otherwise reorder the two.

use crate::support;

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

fn tick() {
    sleep(1ms);
    println("tick");
}

fn main() {
    var got = "";
    scope {
        let r = fork reader();
        let t = fork tick();
        await t;
        got = await r;
    };
    println(f"reader {got}");
}
"#;

const WITHIN: &str = r#"
import std.io;

fn main() {
    let first = scope within 200ms {
        io.read_line().expect("standard I/O")
    } handle failure {
        println("deadline passed");
        .Some("deadline")
    };
    println(first ?? "eof");
    println(io.read_line().expect("standard I/O") ?? "eof");
}
"#;

const LINES: &str = r#"
import std.io;

fn main() {
    for _ in 0..5 {
        match io.read_line().expect("standard I/O") {
            .Some(line) => println(f"[{line}]"),
            .None => {
                break;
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
    println("reading");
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
import std.stream;

fn impatient(started: Sink<i64>) -> string {
    scope within 100ms {
        started.send(1).expect("started");
        io.read_line().expect("standard I/O") ?? "eof"
    } handle failure {
        println("deadline passed");
        "deadline"
    }
}

fn patient(ready: Stream<i64>) -> string {
    ready.recv().expect("other reader started");
    io.read_line().expect("standard I/O") ?? "eof"
}

fn main() {
    var first = "";
    var second = "";
    scope {
        let (started, ready): (Sink<i64>, Stream<i64>) = stream.pipe(1).expect("pipe");
        let x = fork impatient(started);
        let y = fork patient(ready);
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

fn build(dir: &Path, name: &str, source: &str) -> PathBuf {
    let src = dir.join(format!("{name}.hew"));
    std::fs::write(&src, source).expect("write source");
    let out = hew_testutil::compiled_binary_path(dir, name);
    let output = Command::new(hew_binary())
        .current_dir(repo_root())
        .args(["build", crate::support::LINK, "--opt-level", "0"])
        .arg(&src)
        .arg("-o")
        .arg(&out)
        .output()
        .expect("run hew build");
    assert!(
        output.status.success(),
        "hew build {name} failed:\n{}",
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

/// Supply input immediately or in response to one line of output.
enum After {
    Start,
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
            After::Start => {}
            After::Printed(expected) => loop {
                match printed.recv_timeout(Duration::from_secs(10)) {
                    Ok(line) if line == *expected => break,
                    Ok(_) => {}
                    Err(error) => {
                        let _ = child.kill();
                        let _ = child.wait();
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
    loop {
        match printed.recv_timeout(deadline.saturating_duration_since(Instant::now())) {
            Ok(_) => {}
            Err(mpsc::RecvTimeoutError::Disconnected) => break,
            Err(mpsc::RecvTimeoutError::Timeout) => {
                let _ = child.kill();
                let _ = child.wait();
                panic!("program did not close stdout");
            }
        }
    }
    let status = child.wait().expect("reap reader");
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

#[test]
fn silent_stdin_leaves_the_only_worker_free() {
    require_codegen();
    let dir = tempfile::tempdir().expect("tempdir");
    let binary = build(dir.path(), "ticker", TICKER);
    // A blocking read would prevent the other task from reporting its tick.
    let stdout = drive(
        spawn(&binary, Some("1"), false),
        &[(After::Printed("tick"), b"x\n")],
    );
    assert!(stdout.contains("reader x\n"), "{stdout}");
}

#[test]
fn a_deadline_cancels_a_read_and_the_next_read_gets_the_line() {
    require_codegen();
    let dir = tempfile::tempdir().expect("tempdir");
    let binary = build(dir.path(), "within", WITHIN);
    let stdout = drive(
        spawn(&binary, None, true),
        &[(After::Printed("deadline passed"), b"late\n")],
    );
    assert!(stdout.ends_with("deadline\nlate\n"), "{stdout}");
}

#[test]
fn partial_lines_join_and_end_of_input_reports_none() {
    require_codegen();
    let dir = tempfile::tempdir().expect("tempdir");
    let binary = build(dir.path(), "lines", LINES);
    let stdout = drive(
        spawn(&binary, Some("1"), true),
        &[
            (After::Start, b"abc"),
            (After::Start, b"def\n\ncrlf\r\n"),
            (After::Printed("[crlf]"), b"tail"),
        ],
    );
    assert_eq!(stdout, "[abcdef]\n[]\n[crlf]\n[tail]\nend\neof again\n");
}

#[test]
fn concurrent_reads_each_take_one_line() {
    require_codegen();
    let dir = tempfile::tempdir().expect("tempdir");
    let binary = build(dir.path(), "queued", QUEUED);
    for workers in [Some("1"), None] {
        // Start both readers before releasing the buffered lines.
        let stdout = drive(
            spawn(&binary, workers, true),
            &[
                (After::Printed("reading"), b""),
                (After::Printed("reading"), b"one\ntwo\nrest\n"),
            ],
        );
        assert_eq!(
            stdout, "reading\nreading\none two\nrest [rest\n]\n",
            "{workers:?}"
        );
    }
}

#[test]
fn a_cancelled_front_reader_passes_its_turn_to_the_next() {
    require_codegen();
    let dir = tempfile::tempdir().expect("tempdir");
    let binary = build(dir.path(), "turn", TURN);
    let stdout = drive(
        spawn(&binary, None, true),
        &[(After::Printed("deadline passed"), b"late\n")],
    );
    assert_eq!(stdout, "deadline passed\nx deadline\ny late\nafter eof\n");
}

#[test]
fn a_timed_out_read_line_keeps_the_part_of_the_line_it_had() {
    require_codegen();
    let dir = tempfile::tempdir().expect("tempdir");
    let binary = build(dir.path(), "partial", PARTIAL);
    let stdout = drive(
        spawn(&binary, None, true),
        &[
            (After::Start, b"part"),
            (After::Printed("timed out"), b"ial\n"),
        ],
    );
    // Input that has gone idle times out with the same platform-neutral
    // error as input that keeps arriving.
    assert_eq!(stdout, "error TimedOut(0)\ntimed out\nline [partial]\n");
}

#[test]
fn a_line_deadline_holds_while_input_keeps_arriving() {
    require_codegen();
    let dir = tempfile::tempdir().expect("tempdir");
    let binary = build(dir.path(), "endless", ENDLESS);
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
    // Bound the input independently of the child and pace it until its
    // timeout line arrives. The parent can kill a wedged reader even if the
    // writer is blocked on a full pipe.
    let (finish, stop) = mpsc::channel();
    let writer = std::thread::spawn(move || {
        for _ in 0..5000 {
            stdin.write_all(&[b'x'; 4096]).expect("write stdin");
            if stop.recv_timeout(Duration::from_millis(2)).is_ok() {
                stdin.write_all(b"\n").expect("write stdin");
                return;
            }
        }
        panic!("input limit reached");
    });
    let first = printed
        .recv_timeout(Duration::from_secs(10))
        .unwrap_or_else(|error| {
            let _ = child.kill();
            let _ = child.wait();
            panic!("read deadline: {error}");
        });
    finish.send(()).unwrap();
    writer.join().unwrap();
    assert_eq!(first, "timed out: TimedOut(0)");
    let second = printed
        .recv_timeout(Duration::from_secs(10))
        .expect("the rest of the line");
    assert!(
        second.starts_with("line of ") && second.ends_with(" bytes, all x true"),
        "{second}"
    );
    assert!(child.wait().expect("wait").success());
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
    let binary = build(dir.path(), "long_line", LONG_LINE);
    let output = Command::new(&binary)
        .stdin(std::fs::File::open(&input).expect("open input"))
        .output()
        .expect("run program");
    assert!(output.status.success(), "{output:?}");
    assert_eq!(String::from_utf8_lossy(&output.stdout), "200000\nend\n");
}

#[test]
fn a_timed_out_read_all_returns_what_it_read() {
    require_codegen();
    let dir = tempfile::tempdir().expect("tempdir");
    let binary = build(dir.path(), "read_all", READ_ALL);
    // Two lines and part of a third arrive before the deadline, the rest
    // only once the program has reported the timeout.
    let stdout = drive(
        spawn(&binary, None, true),
        &[
            (After::Start, b"one\ntwo\nthr"),
            (After::Printed("timed out"), b"ee\n"),
        ],
    );
    // A deadline is not an OS error: the text is the same on every
    // platform and names no socket.
    assert!(
        stdout.starts_with("read_all failed: TimedOut(0)\ntimed out\n"),
        "{stdout}"
    );
    assert!(stdout.ends_with("rest [one\ntwo\nthree\n]\n"), "{stdout}");
}

/// Explicitly expecting a failed read faults instead of reporting EOF: reading a directory as
/// standard input fails with `EISDIR`.
#[cfg(unix)]
#[test]
fn expecting_a_read_error_traps_instead_of_ending_input() {
    require_codegen();
    let dir = tempfile::tempdir().expect("tempdir");
    let binary = build(dir.path(), "failing", FAILING);
    let output = Command::new(&binary)
        .stdin(std::fs::File::open(dir.path()).expect("open directory"))
        .output()
        .expect("run program");
    let stderr = String::from_utf8_lossy(&output.stderr);
    assert_eq!(output.status.code(), Some(1), "{stderr}");
    assert!(output.stdout.is_empty(), "{:?}", output.stdout);
    let eisdir = std::fs::read(dir.path())
        .expect_err("reading a directory fails with EISDIR")
        .raw_os_error()
        .expect("EISDIR raw os error");
    assert!(
        stderr.contains(&format!("standard I/O: Message: OS error({eisdir}): ")),
        "{stderr}"
    );
}
