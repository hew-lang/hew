#![cfg(unix)]

mod support;

use std::io::{BufRead, BufReader, Read, Write};
use std::net::{Shutdown, TcpListener, TcpStream};
use std::os::unix::process::ExitStatusExt;
use std::path::{Path, PathBuf};
use std::process::{Child, Command, ExitStatus, Stdio};
use std::sync::mpsc;
use std::thread;
use std::time::{Duration, Instant};

use support::{describe_output, hew_binary, repo_root, require_codegen};

const PROCESS_TIMEOUT: Duration = Duration::from_secs(12);

struct ChildGuard(Child);

impl Drop for ChildGuard {
    fn drop(&mut self) {
        let _ = self.0.kill();
        let _ = self.0.wait();
    }
}

fn allocate_loopback_port() -> u16 {
    TcpListener::bind(("127.0.0.1", 0))
        .expect("bind ephemeral loopback listener")
        .local_addr()
        .expect("read loopback listener address")
        .port()
}

fn fixture_source(port: u16) -> String {
    format!(
        r#"
import std.net;
import std.encoding.utf8;

actor Handler {{
    let addr: string;

    receive fn run(unused: i64) {{
        let listener = match net.listen(addr) {{ .Ok(value) => value, .Err(error) => panic("network operation failed"), }};
        println("READY");
        let conn = listener.accept().expect("accept");
        listener.close();
        println("HANDLER_WAITING");
        let data = match conn.recv() {{ .Some(data) => data, .None => panic("connection closed"), }};
        let request = utf8.decode(data) handle error {{
            panic("invalid utf8");
        }};
        println("HANDLER_STARTED:" + request);
        let _ = conn.send(("response:" + request).to_bytes());
        println("HANDLER_DONE");
    }}
}}

fn main() {{
    let handler = spawn Handler {{ addr: "127.0.0.1:{port}" }};
    let _ = mailbox(handler, on_full: .Wait).run(0);
    sleep(750ms);
}}
"#
    )
}

fn compile_fixture(source: &str, dir: &Path, opt_level: u8) -> PathBuf {
    let source_path = dir.join("shutdown_drain_tcp.hew");
    std::fs::write(&source_path, source).expect("write shutdown drain fixture");
    let binary = hew_testutil::compiled_binary_path(dir, "shutdown_drain_tcp");
    let output = Command::new(hew_binary())
        .args(["build", "-o"])
        .arg(&binary)
        .arg(&source_path)
        .arg("--opt-level")
        .arg(opt_level.to_string())
        .current_dir(repo_root())
        .output()
        .expect("invoke hew build");
    assert!(
        output.status.success(),
        "compiling shutdown drain fixture failed\n{}",
        describe_output(&output)
    );
    binary
}

struct RunningFixture {
    child: ChildGuard,
    lines: mpsc::Receiver<String>,
    err_lines: mpsc::Receiver<String>,
    stdout_thread: thread::JoinHandle<Vec<String>>,
    stderr_thread: thread::JoinHandle<String>,
}

fn spawn_fixture(binary: &Path) -> RunningFixture {
    spawn_fixture_with_env(binary, &[])
}

fn spawn_fixture_with_env(binary: &Path, env: &[(&str, &str)]) -> RunningFixture {
    let mut child = Command::new(binary)
        .env("HEW_WORKERS", "2")
        .env("HEW_ACTOR_LEAK_CHECK", "1")
        .envs(env.iter().copied())
        .stdout(Stdio::piped())
        .stderr(Stdio::piped())
        .spawn()
        .expect("spawn shutdown drain fixture");
    let stdout = child.stdout.take().expect("capture fixture stdout");
    let stderr = child.stderr.take().expect("capture fixture stderr");
    let (line_tx, line_rx) = mpsc::channel();
    let stdout_thread = thread::spawn(move || {
        let mut captured = Vec::new();
        for line in BufReader::new(stdout).lines() {
            let line = line.expect("read fixture stdout line");
            let _ = line_tx.send(line.clone());
            captured.push(line);
        }
        captured
    });
    let (err_tx, err_rx) = mpsc::channel();
    let stderr_thread = thread::spawn(move || {
        let mut captured = String::new();
        for line in BufReader::new(stderr).lines() {
            let line = line.expect("read fixture stderr line");
            let _ = err_tx.send(line.clone());
            captured.push_str(&line);
            captured.push('\n');
        }
        captured
    });
    RunningFixture {
        child: ChildGuard(child),
        lines: line_rx,
        err_lines: err_rx,
        stdout_thread,
        stderr_thread,
    }
}

fn wait_for_line(lines: &mpsc::Receiver<String>, prefix: &str) -> String {
    let deadline = Instant::now() + PROCESS_TIMEOUT;
    loop {
        let remaining = deadline.saturating_duration_since(Instant::now());
        assert!(!remaining.is_zero(), "fixture never printed {prefix}");
        let line = lines
            .recv_timeout(remaining)
            .unwrap_or_else(|error| panic!("fixture never printed {prefix}: {error}"));
        if line.starts_with(prefix) {
            return line;
        }
    }
}

fn wait_for_exit(child: &mut ChildGuard) -> ExitStatus {
    let deadline = Instant::now() + PROCESS_TIMEOUT;
    loop {
        if let Some(status) = child.0.try_wait().expect("poll fixture process") {
            return status;
        }
        assert!(
            Instant::now() < deadline,
            "fixture did not exit within {PROCESS_TIMEOUT:?}"
        );
        thread::sleep(Duration::from_millis(10));
    }
}

fn finish_fixture(mut fixture: RunningFixture) -> (ExitStatus, Vec<String>, String) {
    let status = wait_for_exit(&mut fixture.child);
    let stdout = fixture
        .stdout_thread
        .join()
        .expect("join fixture stdout reader");
    let stderr = fixture
        .stderr_thread
        .join()
        .expect("join fixture stderr reader");
    (status, stdout, stderr)
}

#[test]
fn signal_shutdown_stops_root_admission_and_drains_accepted_peer_calls() {
    require_codegen();
    let source = r#"#[resource]
type Ticket {
    id: i64;
}

impl Ticket {
    fn close(consume self) {
        println(f"CLOSED:{self.id}");
    }
}

actor Peer {
    receive fn answer() -> i64 {
        42
    }
}

actor Service {
    var held: Ticket;
    receive fn poll(peer: Peer) -> i64 {
        println("REQUEST_ACCEPTED");
        sleep(200ms);
        let value = peer.answer().expect("accepted handler must finish its peer call");
        println("PEER_REPLY");
        value
    }
}

fn main() {
    let root = Ticket { id: 1 };
    let peer = spawn Peer;
    let service = spawn Service { held: Ticket { id: 2 } };
    loop {
        match service.poll(peer) {
            .Ok(value) => assert(value == 42),
            .Err(_) => break,
        }
    }
    println("ROOT_DONE");
}
"#;
    for opt_level in [0, 2] {
        let dir = tempfile::tempdir().expect("create signal shutdown fixture directory");
        let binary = compile_fixture(source, dir.path(), opt_level);
        let fixture = spawn_fixture(&binary);
        wait_for_line(&fixture.lines, "REQUEST_ACCEPTED");
        let pid = i32::try_from(fixture.child.0.id()).expect("child PID fits pid_t");
        // SAFETY: this live child belongs to the test; SIGTERM invokes its runtime
        // shutdown handler while the accepted service turn is suspended.
        assert_eq!(unsafe { libc::kill(pid, libc::SIGTERM) }, 0);
        let (status, stdout, stderr) = finish_fixture(fixture);
        assert!(status.success(), "shutdown exited {status}: {stderr}");
        assert!(stdout.iter().any(|line| line == "PEER_REPLY"), "{stdout:?}");
        for event in ["ROOT_DONE", "CLOSED:1", "CLOSED:2"] {
            assert_eq!(
                stdout.iter().filter(|line| *line == event).count(),
                1,
                "{stdout:?}"
            );
        }
        // The request names the turn it waits for, and nothing else is said.
        assert!(
            stderr.starts_with("hew: stopping; finishing 1 actor (no deadline).")
                && stderr.lines().count() == 2
                && stderr.contains("hew:   Service#"),
            "the request reports the accepted turn: {stderr}"
        );
    }
}

/// Returning from `main` is not a request to stop: a handler waiting on its
/// connection keeps the program running well past the five seconds the old
/// drain allowed, and still answers when the request arrives.
#[test]
fn a_handler_waiting_after_main_returns_keeps_serving() {
    require_codegen();
    let port = allocate_loopback_port();
    let dir = tempfile::tempdir().expect("create program-end fixture directory");
    let binary = compile_fixture(&fixture_source(port), dir.path(), 0);
    let mut fixture = spawn_fixture(&binary);

    wait_for_line(&fixture.lines, "READY");
    let mut client = TcpStream::connect(("127.0.0.1", port)).expect("connect fixture client");
    client
        .set_read_timeout(Some(PROCESS_TIMEOUT))
        .expect("set client read timeout");
    wait_for_line(&fixture.lines, "HANDLER_WAITING");

    // `main` returned 750ms after spawning; six seconds later the program
    // must still be serving.
    let deadline = Instant::now() + Duration::from_secs(6);
    while Instant::now() < deadline {
        assert!(
            fixture
                .child
                .0
                .try_wait()
                .expect("poll fixture process")
                .is_none(),
            "a waiting handler must hold the program open"
        );
        thread::sleep(Duration::from_millis(50));
    }
    client.write_all(b"request").expect("send the request");
    client
        .shutdown(Shutdown::Write)
        .expect("close client write half");
    let mut response = String::new();
    client
        .read_to_string(&mut response)
        .expect("read the handler's response");
    let (status, stdout, stderr) = finish_fixture(fixture);

    assert!(status.success(), "program exited {status}: {stderr}");
    assert_eq!(
        response, "response:request",
        "stdout={stdout:?} stderr={stderr:?}"
    );
    assert_eq!(
        stdout.iter().filter(|line| *line == "HANDLER_DONE").count(),
        1,
        "the handler completes exactly once: {stdout:?}"
    );
    assert!(
        stderr.is_empty(),
        "a finished program reports nothing: {stderr}"
    );
}

/// A program whose worker announces `STARTED`, then sleeps for `sleep` and
/// announces `FINISHED`. `main` returns at once.
fn sleeping_worker_source(sleep: &str) -> String {
    format!(
        r#"
actor Worker {{
    receive fn work() {{
        println("STARTED");
        sleep({sleep});
        println("FINISHED");
    }}
    #[on(stop)]
    fn stopped() {{
        println("STOP_HOOK");
    }}
}}

fn main() {{
    let worker = spawn Worker;
    let _ = mailbox(worker).work();
}}
"#
    )
}

fn signal(fixture: &RunningFixture, signal: i32) {
    let pid = i32::try_from(fixture.child.0.id()).expect("child PID fits pid_t");
    // SAFETY: this live child belongs to the test.
    assert_eq!(unsafe { libc::kill(pid, signal) }, 0);
}

/// SIGTERM with a turn in flight and no deadline: the turn finishes however
/// long it takes, the request says what it is waiting for, and the program
/// exits with its own status.
#[test]
fn sigterm_lets_accepted_work_finish_with_no_limit() {
    require_codegen();
    for opt_level in [0, 2] {
        let dir = tempfile::tempdir().expect("create program-end fixture directory");
        let binary = compile_fixture(&sleeping_worker_source("6s"), dir.path(), opt_level);
        let fixture = spawn_fixture(&binary);
        wait_for_line(&fixture.lines, "STARTED");
        signal(&fixture, libc::SIGTERM);
        let (status, stdout, stderr) = finish_fixture(fixture);
        assert!(status.success(), "O{opt_level} exited {status}: {stderr}");
        assert_eq!(stdout, ["STARTED", "FINISHED", "STOP_HOOK"], "O{opt_level}");
        assert!(
            stderr.starts_with(
                "hew: stopping; finishing 1 actor (no deadline). Signal again to end now.\n\
                 hew:   Worker#"
            ),
            "O{opt_level}: the request reports what it waits for:\n{stderr}"
        );
    }
}

/// `HEW_SHUTDOWN_WITHIN` bounds a signal-requested shutdown: the sleeping
/// turn is cut at the deadline with a report, its stop hook skipped, and the
/// run fails with status 1, not by the signal.
#[test]
fn the_operator_deadline_cuts_unfinished_work_at_its_instant() {
    require_codegen();
    let dir = tempfile::tempdir().expect("create program-end fixture directory");
    let binary = compile_fixture(&sleeping_worker_source("30s"), dir.path(), 0);
    let fixture = spawn_fixture_with_env(&binary, &[("HEW_SHUTDOWN_WITHIN", "1s")]);
    wait_for_line(&fixture.lines, "STARTED");
    signal(&fixture, libc::SIGTERM);
    let requested = Instant::now();
    let (status, stdout, stderr) = finish_fixture(fixture);
    let elapsed = requested.elapsed();
    assert_eq!(
        status.code(),
        Some(1),
        "a cut fails the run: {status} {stderr}"
    );
    assert!(
        elapsed >= Duration::from_secs(1) && elapsed < Duration::from_secs(3),
        "the cut lands at the one-second deadline, took {elapsed:?}"
    );
    assert_eq!(
        stdout,
        ["STARTED"],
        "the cut skips FINISHED and the stop hook"
    );
    assert!(
        stderr.contains("(within 1s). Signal again to end now.\n")
            && stderr
                .contains("hew: shutdown deadline (1s) reached; cancelled 1 actor\nhew:   Worker#"),
        "the request and the cut are both reported:\n{stderr}"
    );
}

/// The deadline bounds the work left for actors, not `main` itself: at the
/// deadline the sleeping turn is cut and reported while `main` keeps running
/// its own code, and the run fails once `main` returns.
#[test]
fn a_deadline_cuts_actor_work_while_main_finishes_its_own() {
    require_codegen();
    let source = r#"
actor Worker {
    receive fn work() {
        println("STARTED");
        sleep(30s);
        println("FINISHED");
    }
}

fn main() {
    let worker = spawn Worker;
    let _ = mailbox(worker).work();
    sleep(3s);
    println("MAIN_DONE");
}
"#;
    let dir = tempfile::tempdir().expect("create program-end fixture directory");
    let binary = compile_fixture(source, dir.path(), 0);
    let mut fixture = spawn_fixture_with_env(&binary, &[("HEW_SHUTDOWN_WITHIN", "500ms")]);
    wait_for_line(&fixture.lines, "STARTED");
    signal(&fixture, libc::SIGTERM);
    wait_for_line(
        &fixture.err_lines,
        "hew: shutdown deadline (500ms) reached; cancelled 1 actor",
    );
    assert!(
        fixture
            .child
            .0
            .try_wait()
            .expect("poll fixture process")
            .is_none(),
        "the cut leaves main running"
    );
    let (status, stdout, _stderr) = finish_fixture(fixture);
    assert_eq!(status.code(), Some(1), "a cut fails the run: {status}");
    assert_eq!(stdout, ["STARTED", "MAIN_DONE"]);
}

/// A second termination signal after the request ends the process at once,
/// by that signal.
#[test]
fn a_second_signal_ends_the_program_at_once() {
    require_codegen();
    let dir = tempfile::tempdir().expect("create program-end fixture directory");
    let binary = compile_fixture(&sleeping_worker_source("30s"), dir.path(), 0);
    let fixture = spawn_fixture(&binary);
    wait_for_line(&fixture.lines, "STARTED");
    signal(&fixture, libc::SIGTERM);
    // The first request has been made once it reports, so the second
    // arrives during Finish.
    wait_for_line(&fixture.err_lines, "hew: stopping;");
    signal(&fixture, libc::SIGTERM);
    let started = Instant::now();
    let (status, stdout, _stderr) = finish_fixture(fixture);
    assert_eq!(status.signal(), Some(libc::SIGTERM), "{status}");
    assert!(started.elapsed() < Duration::from_secs(2), "ends at once");
    assert_eq!(stdout, ["STARTED"]);
}

/// A cancelled turn blocked in foreign code cannot reach a suspension: after
/// the acknowledgement grace the program reports it and exits 1 without its
/// cleanup.
#[test]
fn a_turn_stuck_in_foreign_code_is_reported_unresponsive() {
    require_codegen();
    let source = r#"
extern "C" {
    fn sleep(seconds: u32) -> u32;
}

actor Indexer {
    receive fn rebuild() {
        println("STARTED");
        unsafe { sleep(30) };
        println("FINISHED");
    }
}

fn main() {
    let indexer = spawn Indexer;
    let _ = mailbox(indexer).rebuild();
}
"#;
    let dir = tempfile::tempdir().expect("create program-end fixture directory");
    let binary = compile_fixture(source, dir.path(), 0);
    let fixture = spawn_fixture_with_env(&binary, &[("HEW_SHUTDOWN_WITHIN", "0s")]);
    wait_for_line(&fixture.lines, "STARTED");
    signal(&fixture, libc::SIGTERM);
    let requested = Instant::now();
    let (status, stdout, stderr) = finish_fixture(fixture);
    assert_eq!(status.code(), Some(1), "{status} {stderr}");
    assert!(
        requested.elapsed() < Duration::from_secs(3),
        "the grace bounds noticing the cancellation, took {:?}",
        requested.elapsed()
    );
    assert_eq!(stdout, ["STARTED"]);
    assert!(
        stderr.contains("hew: shutdown deadline (0s) reached; cancelled 1 actor\n")
            && stderr.contains(" did not yield after cancellation (handler Indexer.rebuild); exiting without its cleanup\n"),
        "{stderr}"
    );
}

/// A shutdown requested by Ctrl-C finishes its work, stops, and then ends
/// the process by SIGINT so a shell or `make` stops too.
#[test]
fn a_completed_sigint_shutdown_ends_by_sigint() {
    require_codegen();
    let dir = tempfile::tempdir().expect("create program-end fixture directory");
    let binary = compile_fixture(&sleeping_worker_source("1s"), dir.path(), 0);
    let fixture = spawn_fixture(&binary);
    wait_for_line(&fixture.lines, "STARTED");
    signal(&fixture, libc::SIGINT);
    let (status, stdout, stderr) = finish_fixture(fixture);
    assert_eq!(status.signal(), Some(libc::SIGINT), "{status} {stderr}");
    assert_eq!(stdout, ["STARTED", "FINISHED", "STOP_HOOK"]);
    assert!(
        stderr.starts_with("hew: stopping; finishing 1 actor (no deadline)."),
        "{stderr}"
    );
}

/// Writing to a closed standard output ends the program by SIGPIPE, as
/// `program | head -1` expects, even though the runtime ignores SIGPIPE for
/// its sockets.
#[test]
fn a_closed_stdout_ends_the_program_by_sigpipe() {
    require_codegen();
    let source = r#"
actor Idle {
    receive fn ping() {}
}

fn main() {
    let _idle = spawn Idle;
    for i in 0..100000000 {
        println(f"line {i}");
    }
}
"#;
    let dir = tempfile::tempdir().expect("create SIGPIPE fixture directory");
    let binary = compile_fixture(source, dir.path(), 0);
    let mut child = ChildGuard(
        Command::new(&binary)
            .stdout(Stdio::piped())
            .stderr(Stdio::piped())
            .spawn()
            .expect("spawn SIGPIPE fixture"),
    );
    let mut stdout = BufReader::new(child.0.stdout.take().expect("capture fixture stdout"));
    let mut first = String::new();
    stdout.read_line(&mut first).expect("read the first line");
    assert_eq!(first, "line 0\n");
    drop(stdout);
    let status = wait_for_exit(&mut child);
    assert_eq!(status.signal(), Some(libc::SIGPIPE), "{status}");
}

/// Programs from the program-end oracles, each with its exact output, exit
/// status and the virtual instant the deterministic run ends at.
const RUN_UNTIL_DONE: &[(&str, &str, &str, i32, u64)] = &[
    (
        "queued work runs to the last message",
        r#"
actor Worker {
    var done: i64 = 0;
    receive fn work(n: i64) {
        sleep(200ms);
        done += 1;
    }
    #[on(stop)]
    fn report() {
        println(f"handled {done}");
    }
}

fn main() {
    let w = spawn Worker;
    for i in 0..100 {
        let _ = mailbox(w, on_full: .Wait).work(i);
    }
    println("submitted");
}
"#,
        "submitted\nhandled 100\n",
        0,
        20_000,
    ),
    (
        "an hour-long sleep after main returns completes",
        r#"
actor Sleeper {
    receive fn go() {
        sleep(1h);
        println("woke");
    }
}

fn main() {
    let s = spawn Sleeper;
    let _ = mailbox(s).go();
    println("main done");
}
"#,
        "main done\nwoke\n",
        0,
        3_600_000,
    ),
    (
        "a pending one-shot timer is delivered",
        r#"
actor Reminder {
    receive fn arm() {
        let _ = mailbox(self, after: 30s).fire();
    }
    receive fn fire() {
        println("fired");
    }
}

fn main() {
    let reminder = spawn Reminder;
    let _ = mailbox(reminder).arm();
    println("main done");
}
"#,
        "main done\nfired\n",
        0,
        30_000,
    ),
    (
        "periodic and idle actors do not hold the program",
        r#"
actor Ticker {
    var ticks: i64 = 0;
    #[every(1s)]
    receive fn tick() {
        ticks += 1;
    }
    #[on(stop)]
    fn report() {
        println(f"ticker stop {ticks}");
    }
}

actor Idle {
    #[on(stop)]
    fn report() {
        println("idle stop");
    }
}

fn main() {
    let _t = spawn Ticker;
    let _i = spawn Idle;
    println("main done");
}
"#,
        "main done\nticker stop 0\nidle stop\n",
        0,
        0,
    ),
    (
        "periodic handlers keep ticking while work remains",
        r#"
actor Flusher {
    var ticks: i64 = 0;
    #[every(50ms)]
    receive fn flush() {
        ticks += 1;
    }
    #[on(stop)]
    fn report() {
        println(f"flushed {ticks >= 18 && ticks <= 22}");
    }
}

actor Busy {
    receive fn work() {
        sleep(1s);
        println("work done");
    }
}

fn main() {
    let _f = spawn Flusher;
    let b = spawn Busy;
    let _ = mailbox(b).work();
}
"#,
        "work done\nflushed true\n",
        0,
        1000,
    ),
    (
        "a consumer whose producer is idle stalls at once",
        r#"
import std.stream;

actor Producer {
    let out: stream.Sink<i64>;
    receive fn produce(n: i64) {
        for i in 0..n {
            let _ = out.send(i);
        }
    }
}

actor Consumer {
    let input: stream.Stream<i64>;
    receive fn consume() {
        var total: i64 = 0;
        loop {
            match input.recv() {
                .Some(v) => {
                    total += v;
                }
                .None => {
                    break;
                }
            }
        }
        println(f"total {total}");
    }
    #[on(stop)]
    fn report() {
        println("consumer stop");
    }
}

fn main() {
    let (tx, rx): (stream.Sink<i64>, stream.Stream<i64>) = match stream.pipe(4) {
        .Ok(pair) => pair,
        .Err(error) => panic(error),
    };
    let producer = spawn Producer { out: tx };
    let consumer = spawn Consumer { input: rx };
    let _ = mailbox(consumer).consume();
    println("main done");
}
"#,
        "main done\nconsumer stop\n",
        1,
        0,
    ),
    (
        "the same pipeline with a producer finishes",
        r#"
import std.stream;

actor Producer {
    receive fn produce(out: stream.Sink<i64>, n: i64) {
        for i in 0..n {
            let _ = out.send(i);
        }
        out.close();
    }
}

actor Consumer {
    let input: stream.Stream<i64>;
    receive fn consume() {
        var total: i64 = 0;
        loop {
            match input.recv() {
                .Some(v) => {
                    total += v;
                }
                .None => {
                    break;
                }
            }
        }
        println(f"total {total}");
    }
    #[on(stop)]
    fn report() {
        println("consumer stop");
    }
}

fn main() {
    let (tx, rx): (stream.Sink<i64>, stream.Stream<i64>) = match stream.pipe(4) {
        .Ok(pair) => pair,
        .Err(error) => panic(error),
    };
    let producer = spawn Producer;
    let consumer = spawn Consumer { input: rx };
    let _ = mailbox(consumer).consume();
    let _ = mailbox(producer).produce(tx, 3);
    println("main done");
}
"#,
        "main done\ntotal 3\nconsumer stop\n",
        0,
        0,
    ),
];

/// Compile `source` at `opt_level`, run it to its end with `env`, and return
/// its output and run report, if the run got far enough to write one.
fn run_to_end(
    source: &str,
    opt_level: u8,
    env: &[(&str, &str)],
) -> (std::process::Output, Option<serde_json::Value>) {
    let dir = tempfile::tempdir().expect("create program-end fixture directory");
    let binary = compile_fixture(source, dir.path(), opt_level);
    let report = dir.path().join("report.json");
    let mut command = Command::new(&binary);
    command
        .envs(env.iter().copied())
        .env("HEW_TEST_REPORT", &report);
    let output = support::run_bounded_command(command, "program-end fixture");
    let report = std::fs::read(&report)
        .ok()
        .map(|bytes| serde_json::from_slice(&bytes).expect("parse the run report"));
    (output, report)
}

#[test]
fn deterministic_programs_run_until_their_work_is_done() {
    require_codegen();
    for (intent, source, stdout, code, virtual_ms) in RUN_UNTIL_DONE {
        for opt_level in [0, 2] {
            let (output, report) = run_to_end(source, opt_level, &[("HEW_DETERMINISTIC", "")]);
            assert_eq!(
                String::from_utf8_lossy(&output.stdout),
                *stdout,
                "O{opt_level}: {intent}\n{}",
                describe_output(&output)
            );
            assert_eq!(output.status.code(), Some(*code), "O{opt_level}: {intent}");
            assert_eq!(
                report.and_then(|report| report["virtual_time_ms"].as_u64()),
                Some(*virtual_ms),
                "O{opt_level}: {intent} ends at its last timer, never later"
            );
        }
    }
}

/// Waits the threaded runtime must not mistake for a stall: each can still
/// be woken by something outside the actors' own turns.
const WAKEABLE_WAITS: &[(&str, &str, &str)] = &[
    (
        "a turn awaiting a forked compute task",
        r#"
fn spin(n: i64) -> i64 {
    var total: i64 = 0;
    for i in 0..n {
        total = (total + i) % 1000003;
    }
    total
}

actor Cruncher {
    receive fn crunch() {
        let task = fork spin(300000000);
        let value = await task;
        println(f"crunched {value >= 0}");
    }
}

fn main() {
    let c = spawn Cruncher;
    let _ = mailbox(c).crunch();
}
"#,
        "crunched true\n",
    ),
    (
        "a turn blocked in an offloaded foreign call",
        r#"
extern "C" {
    #[offload]
    fn usleep(micros: u32) -> i32;
}

actor Sleeper {
    receive fn nap() {
        let _ = unsafe { usleep(300000) };
        println("napped");
    }
}

fn main() {
    let s = spawn Sleeper;
    let _ = mailbox(s).nap();
}
"#,
        "napped\n",
    ),
    (
        "a turn awaiting another actor's slow stop hook",
        r#"
actor Slow {
    #[on(stop)]
    fn finish() {
        sleep(300ms);
        println("slow stopped");
    }
}

actor Watcher {
    let target: Slow;
    receive fn watch() {
        stop(target);
        stopped(target);
        println("watched");
    }
}

fn main() {
    let slow = spawn Slow;
    let w = spawn Watcher { target: slow };
    let _ = mailbox(w).watch();
}
"#,
        "slow stopped\nwatched\n",
    ),
];

#[test]
fn threaded_waits_that_can_still_wake_are_not_stalls() {
    require_codegen();
    for (intent, source, stdout) in WAKEABLE_WAITS {
        for opt_level in [0, 2] {
            let (output, _) = run_to_end(source, opt_level, &[("HEW_WORKERS", "2")]);
            assert!(
                output.status.success(),
                "O{opt_level}: {intent}\n{}",
                describe_output(&output)
            );
            assert_eq!(
                String::from_utf8_lossy(&output.stdout),
                *stdout,
                "O{opt_level}: {intent}"
            );
            assert!(
                output.stderr.is_empty(),
                "O{opt_level}: {intent}\n{}",
                describe_output(&output)
            );
        }
    }
    // Negative control: the idle producer's consumer stalls on the threaded
    // runtime too, reported at once.
    let (_, stall, ..) = RUN_UNTIL_DONE
        .iter()
        .copied()
        .find(|(intent, ..)| intent.contains("stalls"))
        .expect("the stall oracle");
    let (output, _) = run_to_end(stall, 0, &[("HEW_WORKERS", "2")]);
    assert_eq!(
        output.status.code(),
        Some(1),
        "{}",
        describe_output(&output)
    );
    assert_eq!(
        String::from_utf8_lossy(&output.stderr),
        "hew: program cannot finish: 1 actor waits on work that cannot arrive\n\
         hew:   Consumer#2: suspended\n"
    );
}

/// A malformed operator deadline is refused when the runtime starts, before
/// any program work runs.
#[test]
fn a_malformed_operator_deadline_is_a_startup_error() {
    require_codegen();
    let (_, sleeper, ..) = RUN_UNTIL_DONE
        .iter()
        .copied()
        .find(|(intent, ..)| intent.contains("hour-long"))
        .expect("the sleeper oracle");
    let (output, _) = run_to_end(sleeper, 0, &[("HEW_SHUTDOWN_WITHIN", "soon")]);
    assert_eq!(
        output.status.code(),
        Some(1),
        "{}",
        describe_output(&output)
    );
    assert!(output.stdout.is_empty(), "{}", describe_output(&output));
    assert!(
        String::from_utf8_lossy(&output.stderr)
            .contains("HEW_SHUTDOWN_WITHIN: `soon` is not a duration"),
        "{}",
        describe_output(&output)
    );
}

/// An unsupervised root actor blocked in `accept()` is not a fault when
/// SIGTERM cancels it: a task cancelled by a requested shutdown is expected
/// termination, and the process must exit success.
#[test]
fn unsupervised_root_actor_blocked_in_accept_exits_zero_on_sigterm() {
    require_codegen();
    let port = allocate_loopback_port();
    let source = format!(
        r#"
import std.net;

actor Acceptor {{
    let addr: string;
    receive fn start() {{
        let listener = match net.listen(addr) {{ .Ok(value) => value, .Err(_) => panic("listen failed") }};
        println("READY");
        let _conn = listener.accept().expect("accept");
        println("UNREACHABLE");
    }}
}}

fn main() {{
    let acceptor = spawn Acceptor {{ addr: "127.0.0.1:{port}" }};
    // The accept loop never returns on its own; this call keeps main blocked
    // (and the process alive) until shutdown cancels it.
    let _ = acceptor.start();
}}
"#
    );
    for opt_level in [0, 2] {
        let dir = tempfile::tempdir().expect("create accept-cancel fixture directory");
        let binary = compile_fixture(&source, dir.path(), opt_level);
        let mut fixture = spawn_fixture(&binary);
        wait_for_line(&fixture.lines, "READY");
        let pid = i32::try_from(fixture.child.0.id()).expect("child PID fits pid_t");
        // SAFETY: this live child belongs to the test; SIGTERM invokes its
        // runtime shutdown handler while `accept()` is parked with no peer.
        assert_eq!(unsafe { libc::kill(pid, libc::SIGTERM) }, 0);
        let status = wait_for_exit(&mut fixture.child);
        let stdout = fixture
            .stdout_thread
            .join()
            .expect("join fixture stdout reader");
        let stderr = fixture
            .stderr_thread
            .join()
            .expect("join fixture stderr reader");
        assert!(
            status.success(),
            "a shutdown-cancelled accept() must exit success: {status}\nstdout={stdout:?}\nstderr={stderr}"
        );
        assert!(
            !stdout.iter().any(|line| line == "UNREACHABLE"),
            "accept() must not fabricate a connection: {stdout:?}"
        );
        assert!(
            !stderr.contains("actor crash"),
            "a requested-shutdown cancellation is not a crash: {stderr}"
        );
    }
}

/// Negative control for the above: an actor panic unrelated to shutdown is
/// still a real fault and must still fail the process.
#[test]
fn unsupervised_root_actor_panic_is_nonzero_exit() {
    require_codegen();
    let source = r#"
actor Boom {
    receive fn detonate() -> i64 {
        panic("boom");
    }
}

fn main() {
    let b = spawn Boom;
    let _ = b.detonate();
}
"#;
    for opt_level in [0, 2] {
        let dir = tempfile::tempdir().expect("create panic fixture directory");
        let binary = compile_fixture(source, dir.path(), opt_level);
        let fixture = spawn_fixture(&binary);
        let (status, stdout, stderr) = finish_fixture(fixture);
        assert_eq!(
            status.code(),
            Some(1),
            "a real actor panic must still fail the process: stdout={stdout:?} stderr={stderr}"
        );
        assert!(
            stderr.contains("hew: failure: UserPanic (212) at ")
                && stderr.contains("shutdown_drain_tcp.hew:4:15: boom")
                && stderr.contains("handler Boom.detonate"),
            "a real fault must still be reported: {stderr}"
        );
    }
}

/// After SIGTERM starts runtime shutdown, the destination actor is alive but
/// the runtime refuses new root calls. A bare call reports `NodeNotRunning`,
/// never `Dead`; the rejecting views report `LocalShutdown` and keep the
/// request.
#[test]
fn signal_shutdown_refuses_root_calls_as_local_shutdown() {
    require_codegen();
    let source = r#"
actor Saver {
    var n: i64 = 0;
    receive fn tick() {
        n = n + 1;
    }
}

fn main() {
    let saver = spawn Saver;
    saver.tick().expect("a running runtime admits root calls");
    println("READY");
    for i in 0..1000 {
        match saver.tick() {
            .Ok(_) => sleep(10ms),
            .Err(error) => {
                println(f"BARE:{error}");
                match policy(saver, on_full: .Reject).tick() {
                    .Err(ActorError.Rejected(failure)) => println(f"REJECT:{failure.reason}"),
                    _ => println("REJECT:other"),
                }
                match mailbox(saver).tick() {
                    .Err(ActorError.Rejected(failure)) => println(f"MAILBOX:{failure.reason}"),
                    .Ok(_) => println("MAILBOX:accepted"),
                    .Err(_) => println("MAILBOX:uncertain"),
                }
                return;
            }
        }
    }
}
"#;
    for opt_level in [0, 2] {
        let dir = tempfile::tempdir().expect("create shutdown refusal fixture directory");
        let binary = compile_fixture(source, dir.path(), opt_level);
        let fixture = spawn_fixture(&binary);
        wait_for_line(&fixture.lines, "READY");
        let pid = i32::try_from(fixture.child.0.id()).expect("child PID fits pid_t");
        // SAFETY: this live child belongs to the test; SIGTERM invokes its
        // runtime shutdown handler while main keeps calling the actor.
        assert_eq!(unsafe { libc::kill(pid, libc::SIGTERM) }, 0);
        let (status, stdout, stderr) = finish_fixture(fixture);
        assert!(status.success(), "shutdown exited {status}: {stderr}");
        assert_eq!(
            stdout,
            [
                "READY",
                "BARE:NodeNotRunning: the local node is not running or is shutting down",
                "REJECT:LocalShutdown: the local node is shutting down before the send could complete",
                "MAILBOX:LocalShutdown: the local node is shutting down before the send could complete",
            ],
            "O{opt_level} stderr={stderr}"
        );
    }
}

/// Signal `fixture`'s process once it prints READY and collect its run.
fn run_until_signalled(source: &str, opt_level: u8) -> (ExitStatus, Vec<String>, String) {
    let dir = tempfile::tempdir().expect("create signal fixture directory");
    let binary = compile_fixture(source, dir.path(), opt_level);
    let fixture = spawn_fixture(&binary);
    wait_for_line(&fixture.lines, "READY");
    let pid = i32::try_from(fixture.child.0.id()).expect("child PID fits pid_t");
    // SAFETY: this live child belongs to the test.
    assert_eq!(unsafe { libc::kill(pid, libc::SIGTERM) }, 0);
    finish_fixture(fixture)
}

#[test]
fn signal_shutdown_cancels_root_tcp_accept() {
    require_codegen();
    for cleanup_fails in [false, true] {
        let source = format!(
            r#"
import std.net;

fn main() {{
    let listener = net.listen("127.0.0.1:0").expect("listen");
    defer {{
        println("LISTENER_RELEASED");
        if {cleanup_fails} {{ panic("shutdown cleanup failed"); }}
    }}
    println("READY");
    let connection = listener.accept().expect("accept");
    panic("accept completed without a peer");
}}
"#
        );
        for opt_level in [0, 2] {
            let (status, stdout, stderr) = run_until_signalled(&source, opt_level);
            assert_eq!(
                status.success(),
                !cleanup_fails,
                "shutdown exited {status}: {stderr}"
            );
            assert_eq!(
                stdout
                    .iter()
                    .filter(|line| *line == "LISTENER_RELEASED")
                    .count(),
                1,
                "{stdout:?}"
            );
            if cleanup_fails {
                assert!(stderr.contains("shutdown cleanup failed"), "{stderr}");
            } else {
                assert!(stderr.is_empty(), "clean shutdown diagnostics: {stderr}");
            }
        }
    }
}

#[test]
fn signal_shutdown_drains_cancelled_root_children_without_hiding_cleanup_failure() {
    require_codegen();
    for cleanup_fails in [false, true] {
        let source = format!(
            r#"
import std.net;

fn wait() {{ sleep(60s); }}

fn main() {{
    let first = fork wait();
    let second = fork wait();
    let listener = net.listen("127.0.0.1:0").expect("listen");
    defer {{
        println("LISTENER_RELEASED");
        if {cleanup_fails} {{ panic("shutdown cleanup failed"); }}
    }}
    println("READY");
    let connection = listener.accept().expect("accept");
    panic("accept completed without a peer");
}}
"#
        );
        for opt_level in [0, 2] {
            let (status, stdout, stderr) = run_until_signalled(&source, opt_level);
            assert_eq!(
                status.success(),
                !cleanup_fails,
                "O{opt_level}: {status}: {stderr}"
            );
            assert_eq!(
                stdout
                    .iter()
                    .filter(|line| *line == "LISTENER_RELEASED")
                    .count(),
                1,
                "{stdout:?}"
            );
            if cleanup_fails {
                assert!(stderr.contains("shutdown cleanup failed"), "{stderr}");
            } else {
                assert!(stderr.is_empty(), "clean child drain diagnostics: {stderr}");
            }
        }
    }
}

#[test]
fn signal_shutdown_cancels_root_websocket_accept() {
    require_codegen();
    for cleanup_fails in [false, true] {
        let source = format!(
            r#"
import std.net.websocket;

fn main() {{
    let server = websocket.listen("127.0.0.1:0").expect("listen");
    defer {{
        println("LISTENER_RELEASED");
        if {cleanup_fails} {{ panic("shutdown cleanup failed"); }}
    }}
    println("READY");
    let connection = server.accept();
    panic("accept completed without a peer");
}}
"#
        );
        for opt_level in [0, 2] {
            let (status, stdout, stderr) = run_until_signalled(&source, opt_level);
            assert_eq!(
                status.success(),
                !cleanup_fails,
                "shutdown exited {status}: {stderr}"
            );
            assert_eq!(
                stdout
                    .iter()
                    .filter(|line| *line == "LISTENER_RELEASED")
                    .count(),
                1,
                "{stdout:?}"
            );
            if cleanup_fails {
                assert!(stderr.contains("shutdown cleanup failed"), "{stderr}");
            } else {
                assert!(stderr.is_empty(), "clean shutdown diagnostics: {stderr}");
            }
        }
    }
}

/// A `shutdown_signal()` subscriber receives SIGTERM as a request and keeps
/// the runtime admitting its calls: the program finishes its own work and
/// stops by returning from `main`.
#[test]
fn shutdown_signal_subscriber_owns_the_stop_decision() {
    require_codegen();
    let source = r#"
import std.os;

actor Journal {
    var entries: i64 = 0;
    receive fn record() {
        entries += 1;
    }
    receive fn flush() -> i64 {
        entries
    }
}

fn main() {
    let stop = os.shutdown_signal();
    let journal = spawn Journal;
    journal.record().expect("record before the request");
    println("READY");
    for i in 0..1000 {
        let stopping = select {
            request from stop.recv() => true,
            after 10ms => false,
        };
        if stopping {
            println("REQUESTED");
            break;
        }
        journal.record().expect("record while running");
    }
    journal.record().expect("the runtime still admits calls after the request");
    let saved = journal.flush().expect("flush after the request");
    println(f"FLUSHED:{saved > 1}");
}
"#;
    for opt_level in [0, 2] {
        let (status, stdout, stderr) = run_until_signalled(source, opt_level);
        assert!(status.success(), "O{opt_level} exited {status}: {stderr}");
        assert_eq!(
            stdout,
            ["READY", "REQUESTED", "FLUSHED:true"],
            "O{opt_level} {stderr}"
        );
    }
}

/// A subscription works without any actor runtime, and closing it restores
/// the default: the next request starts shutdown, refusing root calls.
#[test]
fn shutdown_signal_without_actors_and_after_close() {
    require_codegen();
    let no_actors = r#"
import std.os;

fn main() {
    let stop = os.shutdown_signal();
    defer {
        println("CLEANUP");
    }
    println("READY");
    match stop.recv() {
        .Some(request) => println("REQUESTED"),
        .None => println("ENDED"),
    }
}
"#;
    let closed = r#"
import std.os;

actor Saver {
    receive fn tick() {}
}

fn main() {
    let stop = os.shutdown_signal();
    stop.close();
    let saver = spawn Saver;
    saver.tick().expect("tick before the request");
    println("READY");
    for i in 0..1000 {
        match saver.tick() {
            .Ok(_) => sleep(10ms),
            .Err(error) => {
                println(f"DEFAULT:{error}");
                return;
            }
        }
    }
}
"#;
    for opt_level in [0, 2] {
        let (status, stdout, stderr) = run_until_signalled(no_actors, opt_level);
        assert!(status.success(), "O{opt_level} exited {status}: {stderr}");
        assert_eq!(
            stdout,
            ["READY", "REQUESTED", "CLEANUP"],
            "O{opt_level} {stderr}"
        );

        let (status, stdout, stderr) = run_until_signalled(closed, opt_level);
        assert!(status.success(), "O{opt_level} exited {status}: {stderr}");
        assert_eq!(
            stdout,
            [
                "READY",
                "DEFAULT:NodeNotRunning: the local node is not running or is shutting down"
            ],
            "O{opt_level} {stderr}"
        );
    }
}

/// A `for` loop over a listener's incoming stream ends when shutdown closes
/// listener admission; it never traps or fabricates a connection.
#[test]
fn signal_shutdown_ends_a_listener_incoming_loop() {
    require_codegen();
    let source = r#"
import std.net;

actor Server {
    receive fn serve() -> i64 {
        let listener = net.listen("127.0.0.1:0").expect("listen");
        var served = 0;
        println("READY");
        for conn in listener.incoming() {
            served += 1;
            conn.close();
        }
        served
    }
}

fn main() {
    let server = spawn Server;
    match server.serve() {
        .Ok(served) => println(f"ENDED:{served}"),
        .Err(error) => println(f"ERROR:{error}"),
    }
}
"#;
    for opt_level in [0, 2] {
        let (status, stdout, stderr) = run_until_signalled(source, opt_level);
        assert!(status.success(), "O{opt_level} exited {status}: {stderr}");
        assert_eq!(stdout, ["READY", "ENDED:0"], "O{opt_level} {stderr}");
    }
}
