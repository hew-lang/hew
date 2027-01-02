#![cfg(unix)]

use crate::support;

use std::io::{BufRead, BufReader, Read, Write};
use std::net::{Shutdown, TcpStream};
use std::os::unix::fs::OpenOptionsExt;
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
        let data = match conn.recv() {{ .Ok(.Some(data)) => data, .Ok(.None) => panic("connection closed"), .Err(error) => panic(to_string(error)), }};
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
    let _ = mailbox(handler).run(0);
}}
"#
    )
}

fn compile_fixture(source: &str, dir: &Path, opt_level: u8) -> PathBuf {
    let source_path = dir.join("shutdown_drain_tcp.hew");
    std::fs::write(&source_path, source).expect("write shutdown drain fixture");
    let binary = hew_testutil::compiled_binary_path(dir, "shutdown_drain_tcp");
    let output = Command::new(hew_binary())
        .args(["build", crate::support::LINK, "-o"])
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
    let mut command = Command::new(binary);
    command.envs(env.iter().copied());
    spawn_command(command)
}

fn spawn_command(mut command: Command) -> RunningFixture {
    let mut child = command
        .env("HEW_WORKERS", "2")
        .env("HEW_ACTOR_LEAK_CHECK", "1")
        .stdin(Stdio::piped())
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

/// After the heading a live main heads the census. The signal can sample it
/// on either side of parking, independently of an actor or stdout marker.
fn stopping_census<'a>(stderr: &'a str, heading: &str) -> std::str::Lines<'a> {
    let mut lines = stderr.lines();
    assert_eq!(lines.next(), Some(heading), "{stderr}");
    assert!(
        matches!(
            lines.next(),
            Some("hew:   main: running" | "hew:   main: suspended")
        ),
        "expected main first in the census:\n{stderr}"
    );
    lines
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
    // Both reader threads capture the full transcript. Their senders close
    // when the process releases its pipes, including on signal termination.
    let deadline = Instant::now() + PROCESS_TIMEOUT;
    for pipe in [&fixture.lines, &fixture.err_lines] {
        loop {
            match pipe.recv_timeout(deadline.saturating_duration_since(Instant::now())) {
                Ok(_) => {}
                Err(mpsc::RecvTimeoutError::Disconnected) => break,
                Err(mpsc::RecvTimeoutError::Timeout) => panic!("fixture kept its output open"),
            }
        }
    }
    let status = fixture.child.0.wait().expect("reap fixture");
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
    let source = r#"import std.os;
import std.stream;
#[resource]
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
        let input = stream.open(os.env("HEW_TEST_RELEASE").expect("path")).expect("open").lines();
        println("STARTED");
        assert(input.recv().expect("line").expect("read") == "finish");
        let value = peer.answer().expect("accepted handler must finish its peer call");
        println("PEER_REPLY");
        value
    }
}

fn main() {
    let root = Ticket { id: 1 };
    let peer = spawn Peer;
    let service = spawn Service { held: Ticket { id: 2 } };
    defer {
        println("ROOT_DONE");
    }
    loop {
        assert(service.poll(peer).expect("service is running") == 42);
    }
}
"#;
    let dir = tempfile::tempdir().expect("create signal shutdown fixture directory");
    let binary = compile_fixture(source, dir.path(), 0);
    let (status, stdout, stderr) = release_after_census(&binary, libc::SIGTERM, "Service");
    assert!(status.success(), "shutdown exited {status}: {stderr}");
    assert!(stdout.iter().any(|line| line == "PEER_REPLY"), "{stdout:?}");
    for event in ["ROOT_DONE", "CLOSED:1", "CLOSED:2"] {
        assert_eq!(
            stdout.iter().filter(|line| *line == event).count(),
            1,
            "{stdout:?}"
        );
    }
    // The request ends `main`, so it names only the turn it waits for.
    let report: Vec<_> = stderr.lines().collect();
    assert!(
        matches!(report.as_slice(),
            ["hew: stopping; finishing 1 actor (no deadline). Signal again to end now.", service]
                if service.starts_with("hew:   Service#")),
        "the request reports the accepted turn: {stderr}"
    );
}

/// Returning from `main` is not a request to stop: a handler waiting on its
/// connection still answers after the runtime has reported main returned.
#[test]
fn a_handler_waiting_after_main_returns_keeps_serving() {
    require_codegen();
    let port = hew_testutil::port::reserve_loopback_port();
    let dir = tempfile::tempdir().expect("create program-end fixture directory");
    let binary = compile_fixture(&fixture_source(port), dir.path(), 0);
    let fixture = spawn_fixture(&binary);

    wait_for_line(&fixture.lines, "READY");
    let mut client = TcpStream::connect(("127.0.0.1", port)).expect("connect fixture client");
    client
        .set_read_timeout(Some(PROCESS_TIMEOUT))
        .expect("set client read timeout");
    wait_for_line(&fixture.lines, "HANDLER_WAITING");

    let held = await_main_returned(&fixture);
    assert!(
        held.iter().any(|line| line.starts_with("hew:   Handler#")),
        "{held:?}"
    );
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
        stderr
            .lines()
            .all(|line| line.starts_with("hew: main ") || line.starts_with("hew:   Handler#")),
        "unexpected output besides the requested census: {stderr}"
    );
}

// With no deadline the parent releases the turn only after seeing the
// shutdown census. The timer keeps the other scenarios independently bounded.
const WORKER: &str = r#"
import std.stream;
import std.os;

actor Worker {
    receive fn work() {
        let path = os.env("HEW_TEST_RELEASE") ?? "";
        if path == "" {
            println("STARTED");
            sleep(30s);
        } else {
            let input = stream.open(path).expect("open").lines();
            println("STARTED");
            assert(input.recv().expect("line").expect("read") == "finish");
        }
        println("FINISHED");
    }
    #[on(stop)]
    fn stopped() { println("STOP_HOOK"); }
}

fn main() {
    let worker = spawn Worker;
    let _ = mailbox(worker).work();
}
"#;

fn signal(fixture: &RunningFixture, signal: i32) {
    let pid = i32::try_from(fixture.child.0.id()).expect("child PID fits pid_t");
    // SAFETY: this live child belongs to the test.
    assert_eq!(unsafe { libc::kill(pid, signal) }, 0);
}

// A signal can release a wait on stdin. A FIFO stays open until the parent
// sees the turn in the census, before it can issue a peer call or finish.
fn release_after_census(
    binary: &Path,
    request: i32,
    actor: &str,
) -> (ExitStatus, Vec<String>, String) {
    let dir = support::tempdir();
    let (path, mut release) = open_fifo(dir.path(), "release");
    let fixture = spawn_fixture_with_env(binary, &[("HEW_TEST_RELEASE", path.to_str().unwrap())]);
    wait_for_line(&fixture.lines, "STARTED");
    signal(&fixture, request);
    wait_for_line(&fixture.err_lines, &format!("hew:   {actor}#"));
    writeln!(release, "finish").unwrap();
    finish_fixture(fixture)
}

/// Each signal scenario starts a fresh worker from the same executable.
#[test]
fn signals_and_deadlines_while_a_worker_holds_the_program_open() {
    require_codegen();
    let dir = support::tempdir();
    let binary = compile_fixture(WORKER, dir.path(), 0);
    // Both signals allow accepted work to finish. Only SIGINT determines the exit.
    for request in [libc::SIGTERM, libc::SIGINT] {
        let (status, stdout, stderr) = release_after_census(&binary, request, "Worker");
        if request == libc::SIGINT {
            assert_eq!(status.signal(), Some(libc::SIGINT), "{status}: {stderr}");
        } else {
            assert!(status.success(), "{status}: {stderr}");
        }
        assert_eq!(stdout, ["STARTED", "FINISHED", "STOP_HOOK"]);
        assert!(
            stderr.starts_with(
                "hew: stopping; finishing 1 actor (no deadline). Signal again to end now.\n"
            ),
            "{stderr}"
        );
    }

    // A deadline cancels the sleeping turn and skips the stop hook.
    let fixture = spawn_fixture_with_env(&binary, &[("HEW_SHUTDOWN_WITHIN", "1s")]);
    wait_for_line(&fixture.lines, "STARTED");
    signal(&fixture, libc::SIGTERM);
    let (status, stdout, stderr) = finish_fixture(fixture);
    assert_eq!(
        status.code(),
        Some(1),
        "a cut fails the run: {status} {stderr}"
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

    let fixture = spawn_fixture(&binary);
    wait_for_line(&fixture.lines, "STARTED");
    // The report can arrive while main is running or while the worker is
    // still entering its sleep. Its count and worker identity are the same.
    signal(&fixture, libc::SIGQUIT);
    let heading = wait_for_line(&fixture.err_lines, "hew: main ");
    assert!(
        heading.ends_with("held open by 1 actor") || heading.ends_with("1 actor holds work"),
        "{heading}"
    );
    let line = wait_for_line(&fixture.err_lines, "hew:   ");
    assert!(line.starts_with("hew:   Worker#"), "{line}");
    signal(&fixture, libc::SIGKILL);
    let (status, _stdout, stderr) = finish_fixture(fixture);
    assert_eq!(status.signal(), Some(libc::SIGKILL), "{status}");
    assert_eq!(stderr.lines().count(), 2, "{stderr}");

    let fixture = spawn_fixture(&binary);
    wait_for_line(&fixture.lines, "STARTED");
    signal(&fixture, libc::SIGTERM);
    // The first request has been made once it reports, so the second
    // arrives during Finish.
    wait_for_line(&fixture.err_lines, "hew: stopping;");
    signal(&fixture, libc::SIGTERM);
    let (status, stdout, _stderr) = finish_fixture(fixture);
    assert_eq!(status.signal(), Some(libc::SIGTERM), "{status}");
    assert_eq!(stdout, ["STARTED"]);
}

/// A crash that nobody recovers decides the status of a stopped program. After
/// SIGINT the signal ends it, so its last line names no status.
#[test]
fn a_crash_before_a_signal_is_reported_as_the_program_ends() {
    require_codegen();
    let dir = support::tempdir();
    let binary = compile_fixture(
        r#"
actor Worker {
    receive fn fail() { panic("bad order"); }
}

fn main() {
    let worker = spawn Worker;
    let _ = worker.fail();
    println("WAITING");
    sleep(60s);
}
"#,
        dir.path(),
        0,
    );
    for request in [libc::SIGTERM, libc::SIGINT] {
        let fixture = spawn_fixture(&binary);
        wait_for_line(&fixture.lines, "WAITING");
        signal(&fixture, request);
        let (status, _stdout, stderr) = finish_fixture(fixture);
        let last = stderr.lines().last();
        if request == libc::SIGINT {
            assert_eq!(status.signal(), Some(libc::SIGINT), "{status}: {stderr}");
            assert_eq!(last, Some("hew: 1 unrecovered actor crash"), "{stderr}");
        } else {
            assert_eq!(status.code(), Some(1), "{status}: {stderr}");
            assert_eq!(
                last,
                Some("hew: exiting 1: 1 unrecovered actor crash"),
                "{stderr}"
            );
        }
    }
}

/// The deadline cuts `main` with the actors: a parked `main` is cancelled,
/// runs its cleanup and is reported first, uncounted.
#[test]
fn a_deadline_cuts_main_and_its_actors() {
    require_codegen();
    let source = r#"import std.os;

actor Worker {
    receive fn work() {
        println("STARTED");
        sleep(30s);
        println("FINISHED");
    }
}

fn main() {
    // A main that has watched for the stop is not ended by the signal.
    let stop = os.shutdown_signal();
    stop.close();
    let worker = spawn Worker;
    let _ = mailbox(worker).work();
    defer {
        println("MAIN_CLEANUP");
    }
    sleep(30s);
    println("MAIN_DONE");
}
"#;
    for opt_level in [0, 2] {
        let dir = tempfile::tempdir().expect("create program-end fixture directory");
        let binary = compile_fixture(source, dir.path(), opt_level);
        let fixture = spawn_fixture_with_env(&binary, &[("HEW_SHUTDOWN_WITHIN", "500ms")]);
        wait_for_line(&fixture.lines, "STARTED");
        signal(&fixture, libc::SIGTERM);
        let (status, stdout, stderr) = finish_fixture(fixture);
        assert_eq!(status.code(), Some(1), "O{opt_level}: {status} {stderr}");
        assert_eq!(stdout, ["STARTED", "MAIN_CLEANUP"], "O{opt_level}");
        let census_and_cut: Vec<_> = stopping_census(
            &stderr,
            "hew: stopping; finishing 1 actor (within 500ms). Signal again to end now.",
        )
        .collect();
        assert!(
            matches!(census_and_cut.as_slice(),
                [worker, "hew: shutdown deadline (500ms) reached; cancelled 1 actor",
                 "hew:   main: suspended", cut_worker]
                    if worker.starts_with("hew:   Worker#") && cut_worker.starts_with("hew:   Worker#")
            ),
            "O{opt_level}: main heads both reports:\n{stderr}"
        );
    }
}

/// A `main` that returns before it reaches a suspension or safepoint simply
/// returns: with no actor work left, the deadline that passed cut nothing.
#[test]
fn a_main_that_returns_past_the_deadline_is_not_cut() {
    require_codegen();
    let source = r#"import std.os;

extern "C" {
    fn usleep(micros: u32) -> i32;
}

actor Idle {
    receive fn ping() {}
    #[on(stop)]
    fn stopped() {
        println("STOP_HOOK");
    }
}

fn main() {
    let stop = os.shutdown_signal();
    stop.close();
    let idle = spawn Idle;
    idle.ping().expect("a running actor answers");
    println("READY");
    // The request's own signal interrupts the first.
    unsafe { usleep(500000) };
    unsafe { usleep(500000) };
    println("MAIN_DONE");
}
"#;
    let dir = tempfile::tempdir().expect("create program-end fixture directory");
    let binary = compile_fixture(source, dir.path(), 0);
    let fixture = spawn_fixture_with_env(&binary, &[("HEW_SHUTDOWN_WITHIN", "100ms")]);
    wait_for_line(&fixture.lines, "READY");
    signal(&fixture, libc::SIGTERM);
    let (status, stdout, stderr) = finish_fixture(fixture);
    assert!(status.success(), "{status} {stderr}");
    assert_eq!(stdout, ["READY", "MAIN_DONE", "STOP_HOOK"]);
    assert_eq!(
        stderr,
        "hew: stopping; finishing main (within 100ms). Signal again to end now.\n\
         hew:   main: running\n"
    );
}

/// A Close cancels the only timer that could still wake work, leaving `main`
/// on a pipe nothing feeds: the stall is reported after the announcement and
/// `main` is cancelled, rather than the program waiting for good.
#[test]
fn a_main_the_close_leaves_waiting_is_a_stall() {
    require_codegen();
    let source = r#"import std.os;
import std.stream;

actor Holder {
    let out: Sink<i64>;
    receive fn arm() {
        let _ = mailbox(self, after: 1h).later();
        println("READY");
    }
    receive fn later() { println("LATER"); }
    #[on(stop)]
    fn finish() { println("HOLDER_STOP"); }
}

fn main() {
    let stop = os.shutdown_signal();
    stop.close();
    let (out, input): (Sink<i64>, Stream<i64>) = stream.pipe(1).expect("pipe");
    let holder = spawn Holder { out: out };
    let _ = mailbox(holder).arm();
    match input.recv() {
        .Some(value) => println(f"GOT:{value}"),
        .None => println("ENDED"),
    }
    println("MAIN_DONE");
}
"#;
    let dir = tempfile::tempdir().expect("create program-end fixture directory");
    let binary = compile_fixture(source, dir.path(), 0);
    let fixture = spawn_fixture(&binary);
    wait_for_line(&fixture.lines, "READY");
    signal(&fixture, libc::SIGTERM);
    let (status, stdout, stderr) = finish_fixture(fixture);
    assert_eq!(status.code(), Some(1), "{status} {stderr}");
    assert_eq!(stdout, ["READY", "HOLDER_STOP"]);
    // Holder prints READY inside its turn, so the signal can find that turn
    // still running. Only the stall report requires main to have parked on
    // the stream by the time its state is sampled.
    let holder = "hew:   Holder#1 handler arm: running";
    let waits_for = if stderr.contains(holder) {
        "1 actor"
    } else {
        "main"
    };
    let stalled = stopping_census(
        &stderr,
        &format!("hew: stopping; finishing {waits_for} (no deadline). Signal again to end now."),
    );
    assert_eq!(
        stalled
            .filter(|line| !line.starts_with(holder))
            .collect::<Vec<_>>(),
        [
            "hew: program cannot finish: main waits on work that cannot arrive",
            "hew:   main: suspended",
        ]
    );
}

/// A `main` blocked in foreign code cannot be cancelled: the deadline still
/// ends the program once the acknowledgement grace passes.
#[test]
fn a_main_stuck_in_foreign_code_is_reported_unresponsive() {
    require_codegen();
    let source = r#"
extern "C" {
    fn sleep(seconds: u32) -> u32;
}

actor Idle {
    receive fn ping() {}
}

fn main() {
    let idle = spawn Idle;
    idle.ping().expect("a running actor answers");
    println("READY");
    // The request's own signal interrupts the first.
    unsafe { sleep(30) };
    unsafe { sleep(30) };
    println("MAIN_DONE");
}
"#;
    let dir = tempfile::tempdir().expect("create program-end fixture directory");
    let binary = compile_fixture(source, dir.path(), 0);
    let fixture = spawn_fixture_with_env(&binary, &[("HEW_SHUTDOWN_WITHIN", "0s")]);
    wait_for_line(&fixture.lines, "READY");
    signal(&fixture, libc::SIGTERM);
    let (status, stdout, stderr) = finish_fixture(fixture);
    assert_eq!(status.code(), Some(1), "{status} {stderr}");
    assert_eq!(stdout, ["READY"]);
    assert!(
        stderr.ends_with(
            "hew: shutdown deadline (0s) reached; cancelled 0 actors\n\
             hew:   main: running\n\
             hew: main did not yield after cancellation; exiting without its cleanup\n"
        ),
        "{stderr}"
    );
}

/// A cancelled turn that reached a suspension has yielded: its cleanup may
/// take as long as it needs, and the run ends once it is done.
#[test]
fn a_cut_waits_for_the_cleanup_of_what_it_cancelled() {
    require_codegen();
    let source = r#"
#[resource]
type Upload {
    id: i64;
}

impl Upload {
    fn close(consume self) {
        println("CLEANED");
    }
}

actor Worker {
    receive fn work() {
        let upload = Upload { id: 1 };
        println("STARTED");
        sleep(30s);
        println(f"FINISHED:{upload.id}");
    }
}

fn main() {
    let worker = spawn Worker;
    let _ = mailbox(worker).work();
}
"#;
    let dir = tempfile::tempdir().expect("create program-end fixture directory");
    let binary = compile_fixture(source, dir.path(), 0);
    let fixture = spawn_fixture_with_env(&binary, &[("HEW_SHUTDOWN_WITHIN", "0s")]);
    wait_for_line(&fixture.lines, "STARTED");
    signal(&fixture, libc::SIGTERM);
    let (status, stdout, stderr) = finish_fixture(fixture);
    assert_eq!(status.code(), Some(1), "{status} {stderr}");
    assert_eq!(stdout, ["STARTED", "CLEANED"], "{stderr}");
    assert!(!stderr.contains("did not yield"), "{stderr}");
}

/// A `main` that has watched for the stop is work until it returns: a
/// termination request that finds only that says so, and how to end the
/// program now.
#[test]
fn a_request_that_waits_only_for_main_says_so() {
    require_codegen();
    let source = r#"import std.os;

actor Idle {
    receive fn ping() {}
}

fn main() {
    let stop = os.shutdown_signal();
    stop.close();
    let idle = spawn Idle;
    idle.ping().expect("a running actor answers");
    println("READY");
    sleep(30s);
}
"#;
    let dir = tempfile::tempdir().expect("create program-end fixture directory");
    let binary = compile_fixture(source, dir.path(), 0);
    let fixture = spawn_fixture(&binary);
    wait_for_line(&fixture.lines, "READY");
    // The reply reaches main before Idle's worker finishes the turn that sent
    // it, so wait until Idle holds no work before asking the program to end.
    await_no_actor_work(&fixture);
    signal(&fixture, libc::SIGTERM);
    wait_for_line(&fixture.err_lines, "hew:   main: ");
    signal(&fixture, libc::SIGTERM);
    let (status, _stdout, stderr) = finish_fixture(fixture);
    assert_eq!(status.signal(), Some(libc::SIGTERM), "{status} {stderr}");
    let stopping = stderr.find("hew: stopping;").map_or("", |at| &stderr[at..]);
    let mut actors = stopping_census(
        stopping,
        "hew: stopping; finishing main (no deadline). Signal again to end now.",
    );
    assert!(actors.next().is_none(), "{stderr}");
}

/// Ask for held-open reports until one says no actor holds work while main
/// runs.
fn await_no_actor_work(fixture: &RunningFixture) {
    let deadline = Instant::now() + PROCESS_TIMEOUT;
    loop {
        signal(fixture, libc::SIGQUIT);
        let heading = wait_for_line(&fixture.err_lines, "hew: main is running; ");
        let held: usize = heading
            .split(' ')
            .find_map(|word| word.parse().ok())
            .unwrap_or_else(|| panic!("no count in {heading:?}"));
        if held == 0 {
            return;
        }
        for _ in 0..held {
            wait_for_line(&fixture.err_lines, "hew:   ");
        }
        assert!(
            Instant::now() < deadline,
            "an actor kept holding work: {heading}"
        );
    }
}

/// Ask for reports until the snapshot observes main after its final turn.
///
/// A source marker printed at the end of main precedes the scheduler's
/// root-finished transition. A report in that interval is a valid
/// `main is running` snapshot, so consume it and ask again.
fn await_main_returned(fixture: &RunningFixture) -> Vec<String> {
    let deadline = Instant::now() + PROCESS_TIMEOUT;
    loop {
        signal(fixture, libc::SIGQUIT);
        let heading = wait_for_line(&fixture.err_lines, "hew: main ");
        let held: usize = heading
            .split(' ')
            .find_map(|word| word.parse().ok())
            .unwrap_or_else(|| panic!("no count in {heading:?}"));
        let actors = (0..held)
            .map(|_| wait_for_line(&fixture.err_lines, "hew:   "))
            .collect();
        if heading.starts_with("hew: main returned ") {
            return actors;
        }
        assert!(
            Instant::now() < deadline,
            "main did not finish after its source marker: {heading}"
        );
    }
}

/// SIGQUIT asks what holds a program open, and the program carries on. One
/// that starts no actor runtime answers like any other.
#[test]
fn a_program_with_no_actors_answers_a_report_request() {
    require_codegen();
    for (body, ended) in [
        // A `main` with no suspension at all, and one parked on a timer.
        ("while spinning() { i += 1; }", "spin"),
        ("sleep(30s);", "sleep"),
    ] {
        let source = format!(
            r#"
fn spinning() -> bool {{
    true
}}

fn main() {{
    var i = 0;
    println("READY");
    {body}
    println(f"{{i}}");
}}
"#
        );
        for opt_level in [0, 2] {
            let dir = tempfile::tempdir().expect("create program-end fixture directory");
            let binary = compile_fixture(&source, dir.path(), opt_level);
            let fixture = spawn_fixture(&binary);
            wait_for_line(&fixture.lines, "READY");
            for _ in 0..2 {
                signal(&fixture, libc::SIGQUIT);
                wait_for_line(
                    &fixture.err_lines,
                    "hew: main is running; 0 actors hold work",
                );
            }
            signal(&fixture, libc::SIGTERM);
            let (status, stdout, stderr) = finish_fixture(fixture);
            assert_eq!(
                status.signal(),
                Some(libc::SIGTERM),
                "{ended} O{opt_level}: the program carried on until SIGTERM: {status} {stderr}"
            );
            assert_eq!(stdout, ["READY"], "{ended} O{opt_level}");
        }
    }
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
    let (status, stdout, stderr) = finish_fixture(fixture);
    assert_eq!(status.code(), Some(1), "{status} {stderr}");
    assert_eq!(stdout, ["STARTED"]);
    assert!(
        stderr.contains("hew: shutdown deadline (0s) reached; cancelled 1 actor\n")
            && stderr.contains(" did not yield after cancellation (handler rebuild); exiting without its cleanup\n"),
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
        let _ = mailbox(w).work(i);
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
        "main done\nidle stop\nticker stop 0\n",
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
        for attempt in 0..4 {
            match input.recv() {
                .Some(v) => {
                    assert(attempt < 3);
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
        .Err(error) => panic(to_string(error)),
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
        for attempt in 0..4 {
            match input.recv() {
                .Some(v) => {
                    assert(attempt < 3);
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
        .Err(error) => panic(to_string(error)),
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

/// Compile `source`, run it to its end with `env`, and return
/// its output and run report, if the run got far enough to write one.
fn run_to_end(
    source: &str,
    env: &[(&str, &str)],
) -> (std::process::Output, Option<serde_json::Value>) {
    let dir = tempfile::tempdir().expect("create program-end fixture directory");
    let binary = compile_fixture(source, dir.path(), 0);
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
        let (output, report) = run_to_end(source, &[("HEW_DETERMINISTIC", "schedule=fifo")]);
        assert_eq!(
            String::from_utf8_lossy(&output.stdout),
            *stdout,
            "{intent}\n{}",
            describe_output(&output)
        );
        assert_eq!(output.status.code(), Some(*code), "{intent}");
        assert_eq!(
            report.and_then(|report| report["virtual_time_ms"].as_u64()),
            Some(*virtual_ms),
            "{intent} ends at its last timer, never later"
        );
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
        let (output, _) = run_to_end(source, &[("HEW_WORKERS", "2")]);
        assert!(
            output.status.success(),
            "{intent}\n{}",
            describe_output(&output)
        );
        assert_eq!(String::from_utf8_lossy(&output.stdout), *stdout, "{intent}");
        assert!(
            output.stderr.is_empty(),
            "{intent}\n{}",
            describe_output(&output)
        );
    }
    // Negative control: the idle producer's consumer stalls on the threaded
    // runtime too, reported at once.
    let (_, stall, ..) = RUN_UNTIL_DONE
        .iter()
        .copied()
        .find(|(intent, ..)| intent.contains("stalls"))
        .expect("the stall oracle");
    let (output, _) = run_to_end(stall, &[("HEW_WORKERS", "2")]);
    assert_eq!(
        output.status.code(),
        Some(1),
        "{}",
        describe_output(&output)
    );
    assert_eq!(
        String::from_utf8_lossy(&output.stderr),
        "hew: program cannot finish: 1 actor waits on work that cannot arrive\n\
         hew:   Consumer#2 handler consume: waiting on a stream\n"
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
    let no_actors = r#"fn main() { println("ENTERED"); }"#;
    for source in [sleeper, no_actors] {
        let (output, _) = run_to_end(source, &[("HEW_SHUTDOWN_WITHIN", "soon")]);
        assert_eq!(
            output.status.code(),
            Some(1),
            "{}",
            describe_output(&output)
        );
        assert!(output.stdout.is_empty(), "{}", describe_output(&output));
        assert_eq!(
            String::from_utf8_lossy(&output.stderr),
            "hew: HEW_SHUTDOWN_WITHIN: `soon` is not a duration (write e.g. `25s`)\n",
        );
    }
}

/// A shutdown request ends an actor's parked `accept()` with `Cancelled`: the
/// turn decides what that means, and one that handles it is no fault.
#[test]
fn a_request_ends_an_actors_parked_accept() {
    require_codegen();
    let source = r#"
import std.net;

actor Acceptor {
    receive fn start() {
        let listener = net.listen("127.0.0.1:0").expect("listen");
        println("READY");
        let outcome = match listener.accept() {
            .Ok(_) => "accepted",
            .Err(.Cancelled(_)) => "cancelled",
            .Err(_) => "failed",
        };
        println(f"ACCEPT:{outcome}");
    }
}

fn main() {
    let acceptor = spawn Acceptor;
    acceptor.start().expect("start");
    println("UNREACHABLE");
}
"#;
    let (status, stdout, stderr) = run_until_signalled(source, 0);
    assert!(status.success(), "exited {status}: {stderr}");
    assert_eq!(stdout, ["READY", "ACCEPT:cancelled"], "{stderr}");
}

/// An actor panic unrelated to shutdown is a real fault and fails the process.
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

/// After SIGTERM starts runtime shutdown, the next call, send or process that
/// `main` starts ends it: its deferred actions run, nothing is reported and
/// the turn it left running finishes.
#[test]
fn signal_shutdown_ends_main_at_its_next_work() {
    require_codegen();
    let source = r#"
import std.process;

actor Saver {
    var n: i64 = 0;
    receive fn tick() {
        n = n + 1;
    }
    receive fn upload() {
        sleep(500ms);
        println("UPLOADED");
    }
}

fn main() {
    let saver = spawn Saver;
    let uploader = spawn Saver;
    saver.tick().expect("a running runtime admits root calls");
    let _ = mailbox(uploader).upload();
    defer {
        println("CLEANUP");
    }
    println("READY");
    for i in 0..1000 {
        WORK
        sleep(10ms);
    }
    println("UNREACHABLE");
}
"#;
    for (opt_level, work) in [
        (2, r#"saver.tick().expect("tick");"#),
        (0, r#"mailbox(saver).tick().expect("tick");"#),
        (0, r#"process.run("true").expect("run");"#),
        (
            0,
            r#"process.start(process.command("true", [])).expect("start");"#,
        ),
    ] {
        let source = &source.replace("WORK", work);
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
            ["READY", "CLEANUP", "UPLOADED"],
            "O{opt_level} {work} stderr={stderr}"
        );
        assert!(!stderr.contains("failure"), "{work}: {stderr}");
    }
}

/// A signal ends a `main` that never watches for the stop, wherever it is:
/// in a wait, in a loop, in a call to a worker or waiting for its children.
/// Its deferred actions run, nothing is reported and the exit is clean.
#[test]
fn a_signal_ends_main_wherever_it_is() {
    require_codegen();
    let source = r#"
actor Idle {
    receive fn ping() {}
}

fn wait() {
    sleep(1h);
}

gen fn silent() -> i64 {
    var x = 1;
    for i in 0..1000000000000 {
        x = (x * 31 + i) % 1000003;
    }
    yield x;
}

type Label {
    text: string;
}

impl Clone for Label {
    fn clone(self) -> Self {
        let text = scope { f"{self.text}!" } handle failure { "" };
        Label { text: text }
    }
}

fn copy_in_defer() {
    let labels = [Label { text: "a" }];
    defer {
        println(labels[0..1].len());
    }
}

fn compute() {
    var x = 1;
    for i in 0..1000000000000 {
        x = (x * 31 + i) % 1000003;
    }
    println(f"{x}");
}

fn main() {
    let idle = spawn Idle;
    idle.ping().expect("ping");
    defer {
        println("CLEANUP");
    }
    println("READY");
    WORK
    println("UNREACHABLE");
}
"#;
    let spin = r#"var x = 1;
    for i in 0..1000000000000 {
        x = (x * 31 + i) % 1000003;
    }
    println(f"{x}");"#;
    let fork = "let first = fork wait();\n    let second = fork wait();\n    await first;\n    await second;";
    for (opt_level, work) in [
        (0, "sleep(1h);"),
        (2, "sleep(1h);"),
        (0, spin),
        (2, spin),
        (0, "for x in silent() { println(f\"{x}\"); }"),
        (0, "copy_in_defer(); compute();"),
        (0, fork),
        (0, "loop { idle.ping().expect(\"ping\"); }"),
    ] {
        let source = source.replace("WORK", work);
        let (status, stdout, stderr) = run_until_signalled(&source, opt_level);
        assert!(status.success(), "O{opt_level} {work}: {status} {stderr}");
        // `copy_in_defer` prints what its deferred copy holds.
        let ended: Vec<_> = stdout.iter().filter(|line| *line != "1").collect();
        assert_eq!(ended, ["READY", "CLEANUP"], "O{opt_level} {work}: {stderr}");
    }
}

/// A program without actors has no runtime to stop, and its `main` still ends
/// with its cleanup. SIGINT then ends the process, as it does with actors.
#[test]
fn a_signal_runs_the_cleanup_of_a_program_without_actors() {
    require_codegen();
    let deferred = "defer { println(\"CLEANUP\"); }";
    let resource = "let _guard = Guard { name: \"CLEANUP\" };";
    let spin = "var x = 1; for i in 0..1000000000000 { x = (x * 31 + i) % 1000003; } println(x);";
    for (cleanup, work) in [
        (deferred, "sleep(1h);"),
        (deferred, spin),
        (resource, "sleep(1h);"),
    ] {
        let source = format!(
            r#"
#[resource]
type Guard {{
    name: string;
}}

impl Guard {{
    fn close(consume self) {{
        println(self.name);
    }}
}}

fn main() {{
    {cleanup}
    println("READY");
    {work}
    println("UNREACHABLE");
}}
"#
        );
        let dir = support::tempdir();
        let binary = compile_fixture(&source, dir.path(), 0);
        for request in [libc::SIGTERM, libc::SIGINT] {
            let fixture = spawn_fixture(&binary);
            wait_for_line(&fixture.lines, "READY");
            signal(&fixture, request);
            let (status, stdout, stderr) = finish_fixture(fixture);
            assert_eq!(stdout, ["READY", "CLEANUP"], "{work}: {status} {stderr}");
            assert_eq!(stderr, "", "{work}");
            if request == libc::SIGINT {
                assert_eq!(status.signal(), Some(libc::SIGINT), "{work}: {status}");
            } else {
                assert!(status.success(), "{work}: {status}");
            }
        }
    }
}

/// A shell starts a background job with SIGINT ignored, and it stays ignored.
#[test]
fn a_program_without_actors_keeps_an_ignored_interrupt() {
    require_codegen();
    let dir = support::tempdir();
    let source = "fn main() { defer { println(\"CLEANUP\"); } println(\"READY\"); sleep(1h); }";
    let binary = compile_fixture(source, dir.path(), 0);
    let mut command = Command::new("sh");
    command
        .args(["-c", "trap '' INT; exec \"$0\""])
        .arg(&binary);
    let fixture = spawn_command(command);
    wait_for_line(&fixture.lines, "READY");
    signal(&fixture, libc::SIGINT);
    signal(&fixture, libc::SIGTERM);
    let (status, stdout, stderr) = finish_fixture(fixture);
    // SIGINT would have ended it by that signal.
    assert!(status.success(), "{status}: {stderr}");
    assert_eq!(stdout, ["READY", "CLEANUP"]);
}

/// The signal ends `main`, and not what it asked for: the turn it waits on
/// and the one queued behind it both finish before the program ends.
#[test]
fn a_signal_that_ends_main_finishes_the_calls_it_made() {
    require_codegen();
    let source = r#"
actor Saver {
    receive fn save(n: i64) -> i64 {
        println(f"SAVING:{n}");
        sleep(300ms);
        println(f"SAVED:{n}");
        n
    }
}

fn save(saver: Saver, n: i64) -> i64 {
    saver.save(n).expect("save")
}

fn main() {
    let saver = spawn Saver;
    let first = fork save(saver, 1);
    sleep(100ms);
    let second = fork save(saver, 2);
    sleep(50ms);
    println("READY");
    println(f"UNREACHABLE:{await first} {await second}");
}
"#;
    let (status, stdout, stderr) = run_until_signalled(source, 0);
    assert!(status.success(), "{status} {stderr}");
    assert_eq!(
        stdout,
        ["SAVING:1", "READY", "SAVED:1", "SAVING:2", "SAVED:2"],
        "{stderr}"
    );
}

/// A signal that lands before `main`'s first `os.wait_for_shutdown()` still
/// leaves the end to it: `main` is only marked while it runs, and that wait
/// makes it take part.
#[test]
fn a_signal_before_the_first_wait_for_shutdown_still_lets_main_save() {
    require_codegen();
    let source = r#"import std.os;

extern "C" {
    fn usleep(micros: u32) -> i32;
}

actor Saver {
    receive fn save() {
        println("SAVED");
    }
}

fn main() {
    let saver = spawn Saver;
    println("READY");
    // The request's own signal interrupts the first.
    unsafe { usleep(500000) };
    unsafe { usleep(500000) };
    os.wait_for_shutdown();
    saver.save().expect("save");
    println("MAIN_DONE");
}
"#;
    let (status, stdout, stderr) = run_until_signalled(source, 0);
    assert!(status.success(), "{status} {stderr}");
    assert_eq!(stdout, ["READY", "SAVED", "MAIN_DONE"], "{stderr}");
}

/// A deadline that cut `main` has said how the program ends. Its cleanup then
/// outlasts the second after which a silent stop would speak, without a word.
#[test]
fn a_cut_is_reported_once_however_long_the_cleanup() {
    require_codegen();
    let source = r#"
actor Idle {
    receive fn ping() {}
}

fn main() {
    let idle = spawn Idle;
    idle.ping().expect("ping");
    defer {
        let started = instant.now();
        while instant.now().duration_since(started) < 1500ms {}
        println("CLEAN");
    }
    println("READY");
    var x = 1;
    loop { x = (x * 31 + 7) % 1000003; }
}
"#;
    let dir = tempfile::tempdir().expect("create program-end fixture directory");
    let binary = compile_fixture(source, dir.path(), 0);
    let fixture = spawn_fixture_with_env(&binary, &[("HEW_SHUTDOWN_WITHIN", "0s")]);
    wait_for_line(&fixture.lines, "READY");
    signal(&fixture, libc::SIGTERM);
    let (status, stdout, stderr) = finish_fixture(fixture);
    assert_eq!(stdout, ["READY", "CLEAN"], "{status} {stderr}");
    assert!(!stderr.contains("stopping"), "{stderr}");
}

/// A deferred action that computes past the acknowledgement grace still runs
/// to its end: in `main`, in a function it calls and in an actor's turn.
#[test]
fn a_deadline_does_not_cut_a_deferred_action() {
    require_codegen();
    let source = r#"import std.os;

fn clean(name: string) {
    let started = instant.now();
    var x = 1;
    while instant.now().duration_since(started) < 1500ms {
        x = (x * 31 + 7) % 1000003;
    }
    println(f"{name}:{x > 0}");
}

fn hold(worker: Worker) {
    defer {
        let started = instant.now();
        while instant.now().duration_since(started) < 1500ms {}
        println("CALL_CLEAN");
    }
    let _ = mailbox(worker).work();
    sleep(1h);
}

actor Worker {
    receive fn work() {
        defer {
            clean("TURN_CLEAN");
        }
        println("STARTED");
        sleep(1h);
    }
}

fn main() {
    let stop = os.shutdown_signal();
    stop.close();
    let worker = spawn Worker;
    defer {
        clean("MAIN_CLEAN");
    }
    // The worker reports its start only once every cleanup is in place.
    hold(worker);
}
"#;
    for opt_level in [0, 2] {
        let dir = tempfile::tempdir().expect("create program-end fixture directory");
        let binary = compile_fixture(source, dir.path(), opt_level);
        let fixture = spawn_fixture_with_env(&binary, &[("HEW_SHUTDOWN_WITHIN", "0s")]);
        wait_for_line(&fixture.lines, "STARTED");
        signal(&fixture, libc::SIGTERM);
        let (status, mut stdout, stderr) = finish_fixture(fixture);
        assert_eq!(status.code(), Some(1), "O{opt_level}: {status} {stderr}");
        stdout.sort();
        assert_eq!(
            stdout,
            [
                "CALL_CLEAN",
                "MAIN_CLEAN:true",
                "STARTED",
                "TURN_CLEAN:true"
            ],
            "O{opt_level}: {stderr}"
        );
        assert!(!stderr.contains("did not yield"), "O{opt_level}: {stderr}");
    }
}

/// A stop that has only cleanup or a stop hook left says nothing at first,
/// and names it once it takes longer than a moment.
#[test]
fn a_slow_cleanup_says_what_the_stop_waits_for() {
    require_codegen();
    let source = r#"
extern "C" {
    fn usleep(micros: u32) -> i32;
}

actor Idle {
    receive fn ping() {}
    #[on(stop)]
    fn stopped() {
        HOOK
        println("STOPPED");
    }
}

fn main() {
    let idle = spawn Idle;
    idle.ping().expect("ping");
    defer {
        CLEANUP
        println("CLEANUP");
    }
    println("READY");
    sleep(1h);
}
"#;
    for (hook, cleanup, line) in [
        ("let _ = unsafe { usleep(30000000) };", "", "hew:   Idle#"),
        (
            "",
            "let _ = unsafe { usleep(30000000) };",
            "hew:   main: running",
        ),
    ] {
        let source = source
            .replace("HOOK", hook)
            .replace("CLEANUP\n", &format!("{cleanup}\n"));
        let dir = tempfile::tempdir().expect("create program-end fixture directory");
        let binary = compile_fixture(&source, dir.path(), 0);
        let fixture = spawn_fixture(&binary);
        wait_for_line(&fixture.lines, "READY");
        await_no_actor_work(&fixture);
        signal(&fixture, libc::SIGTERM);
        wait_for_line(&fixture.err_lines, "hew: stopping; finishing ");
        wait_for_line(&fixture.err_lines, line);
        signal(&fixture, libc::SIGTERM);
        let (status, _, stderr) = finish_fixture(fixture);
        assert_eq!(status.signal(), Some(libc::SIGTERM), "{status} {stderr}");
    }
}

/// The signal ends a `main` that owns a supervisor too: the child's accepted
/// turn finishes, its stop hook runs, and nothing restarts.
#[test]
fn a_signal_ends_main_over_a_supervisor() {
    require_codegen();
    let source = r#"
actor Worker {
    receive fn job() {
        println("READY");
        sleep(300ms);
        println("JOB_DONE");
    }
    #[on(stop)]
    fn stopped() {
        println("STOPPED");
    }
}

supervisor Tree {
    child worker: Worker;
}

fn main() {
    let tree = spawn Tree;
    let _ = mailbox(tree.worker).job();
    defer {
        println("CLEANUP");
    }
    sleep(1h);
    println("UNREACHABLE");
}
"#;
    let (status, stdout, stderr) = run_until_signalled(source, 0);
    assert!(status.success(), "{status} {stderr}");
    let mut first = stdout.clone();
    first.sort();
    assert_eq!(
        first,
        ["CLEANUP", "JOB_DONE", "READY", "STOPPED"],
        "{stderr}"
    );
    assert_eq!(stdout.last().map(String::as_str), Some("STOPPED"));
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

/// A shutdown request ends `main`'s parked accepts with `Cancelled`. A `main`
/// that returns on it ends the program quietly; a failing cleanup still fails.
#[test]
fn a_request_ends_mains_parked_accept() {
    require_codegen();
    for (module, listen, accept) in [
        ("net", "net.listen", "listener.accept()"),
        ("net.websocket", "websocket.listen", "listener.accept()"),
    ] {
        let source = format!(
            r#"
import std.os;
import std.{module};

fn main() {{
    let listener = {listen}("127.0.0.1:0").expect("listen");
    defer {{
        println("LISTENER_RELEASED");
        if os.env("HEW_TEST_FAIL").expect("mode") == "yes" {{ panic("shutdown cleanup failed"); }}
    }}
    println("READY");
    match {accept} {{
        .Ok(_) => println("ACCEPTED"),
        .Err(.Cancelled(_)) => println("CANCELLED"),
        .Err(error) => println(f"FAILED:{{error}}"),
    }}
}}
"#
        );
        let dir = support::tempdir();
        let binary = compile_fixture(&source, dir.path(), 0);
        for cleanup_fails in [false, true] {
            let mode = if cleanup_fails { "yes" } else { "no" };
            let fixture = spawn_fixture_with_env(&binary, &[("HEW_TEST_FAIL", mode)]);
            wait_for_line(&fixture.lines, "READY");
            signal(&fixture, libc::SIGTERM);
            let (status, stdout, stderr) = finish_fixture(fixture);
            assert_eq!(
                stdout,
                ["READY", "CANCELLED", "LISTENER_RELEASED"],
                "{module} {stderr}"
            );
            assert_eq!(
                status.success(),
                !cleanup_fails,
                "{module} exited {status}: {stderr}"
            );
            if cleanup_fails {
                assert!(stderr.contains("shutdown cleanup failed"), "{stderr}");
            } else {
                // The signal may sample main before, during or after the accept.
                let running = "hew: stopping; finishing main (no deadline). Signal \
                               again to end now.\nhew:   main: running\n";
                assert!(
                    stderr.is_empty()
                        || stderr == running
                        || stderr == running.replace("main: running", "main: suspended"),
                    "unexpected shutdown report: {stderr}"
                );
            }
        }
    }
}

/// Create a fresh FIFO in the test directory.
fn create_fifo(dir: &Path, name: &str) -> PathBuf {
    let path = dir.join(name);
    let c_path =
        std::ffi::CString::new(path.to_str().expect("UTF-8 path")).expect("a path has no NUL");
    // SAFETY: the path is a valid NUL-terminated string.
    assert_eq!(unsafe { libc::mkfifo(c_path.as_ptr(), 0o600) }, 0);
    path
}

fn open_fifo(dir: &Path, name: &str) -> (PathBuf, std::fs::File) {
    let path = create_fifo(dir, name);
    let fifo = std::fs::OpenOptions::new()
        .read(true)
        .write(true)
        .open(&path)
        .expect("open FIFO");
    (path, fifo)
}

/// Wait until the report shows the turn parked on `wait` before signalling
/// Close.
fn await_suspended(fixture: &RunningFixture, actor: &str, wait: &str) {
    let prefix = format!("hew:   {actor}");
    let deadline = Instant::now() + PROCESS_TIMEOUT;
    loop {
        signal(fixture, libc::SIGQUIT);
        let reader = wait_for_line(&fixture.err_lines, &prefix);
        if reader.ends_with(wait) {
            return;
        }
        assert!(Instant::now() < deadline, "reader never parked: {reader}");
    }
}

#[test]
fn close_preserves_fifo_stdin_and_child_transfers() {
    require_codegen();
    for (resource, setup, read, wait) in [
        (
            "FIFO",
            r#"let input = stream.open("PATH").expect("open").lines();"#,
            r#"input.recv().expect("line").expect("read succeeded")"#,
            "handler run: waiting on a stream",
        ),
        (
            "child stdout",
            r#"
            let cmd = process.Command {
                program: "cat", args: ["PATH"], stdin: .Null, stdout: .Piped, stderr: .Null,
            };
            let child = process.start(cmd).expect("start");
            let input = child.stdout().expect("stdout").lines();
"#,
            r#"input.recv().expect("line").expect("read succeeded")"#,
            "handler run: waiting on a stream",
        ),
        (
            "stdin",
            "",
            r#"io.read_line().expect("read").expect("line")"#,
            "handler run: waiting on I/O",
        ),
    ] {
        let source = r#"
import std.io;
import std.os;
import std.process;
import std.stream;

actor Reader {
    receive fn run() {
        SETUP
        println("ready");
        assert(READ == "one");
        println("reading");
        assert(READ == "before and after");
        os.wait_for_shutdown();
        assert(READ == "later");
        println("complete");
    }
}

fn main() {
    // The signal must not end `main` before its wait.
    os.shutdown_signal().close();
    let reader = spawn Reader;
    let _ = mailbox(reader).run();
    os.wait_for_shutdown();
    println("closed");
}
"#;
        let dir = tempfile::tempdir().expect("transfer directory");
        let (path, mut fifo) = open_fifo(dir.path(), "input");
        let source = source
            .replace("SETUP", setup)
            .replace("PATH", path.to_str().expect("UTF-8 path"))
            .replace("READ", read);
        let binary = compile_fixture(&source, dir.path(), 0);
        for engine in [&[][..], &[("HEW_DETERMINISTIC", "")]] {
            let mut fixture = spawn_fixture_with_env(&binary, engine);
            let mut stdin = fixture.child.0.stdin.take().expect("stdin");
            let writer: &mut dyn Write = if resource == "stdin" {
                &mut stdin
            } else {
                &mut fifo
            };
            wait_for_line(&fixture.lines, "ready");
            writer.write_all(b"one\nbefore ").expect("write prefix");
            wait_for_line(&fixture.lines, "reading");
            await_suspended(&fixture, "Reader#", wait);
            signal(&fixture, libc::SIGTERM);
            wait_for_line(&fixture.lines, "closed");
            writer
                .write_all(b"and after\nlater\n")
                .expect("write suffix");
            let (status, lines, stderr) = finish_fixture(fixture);
            assert!(
                status.success(),
                "{resource} {engine:?}: {status}: {stderr}"
            );
            assert_eq!(lines.last().map(String::as_str), Some("complete"));
        }
    }
}

/// The writer can reach a FIFO before its reader. The driver must be free
/// to run the reader that opens the other end and completes the transfer.
#[test]
fn a_parked_fifo_open_survives_close_and_yields_to_its_peer() {
    require_codegen();
    let dir = tempfile::tempdir().expect("FIFO directory");
    let path = create_fifo(dir.path(), "rendezvous");
    let source = r#"
import std.fs;
import std.os;

actor Writer {
    receive fn send() {
        println("opening");
        let file = fs.open_write("PATH").expect("open writer");
        file.write(b"delivered").expect("write");
    }
}

fn main() {
    // The signal must not end `main` before its wait.
    os.shutdown_signal().close();
    let writer = spawn Writer;
    let _ = mailbox(writer).send();
    os.wait_for_shutdown();
    let file = fs.open_read("PATH").expect("open reader");
    assert(file.read().expect("read") == b"delivered");
    println("complete");
}
"#
    .replace("PATH", path.to_str().expect("UTF-8 path"));
    let binary = compile_fixture(&source, dir.path(), 0);
    for engine in [&[][..], &[("HEW_DETERMINISTIC", "")]] {
        let fixture = spawn_fixture_with_env(&binary, engine);
        wait_for_line(&fixture.lines, "opening");
        await_suspended(&fixture, "Writer#", "handler send: waiting on I/O");
        signal(&fixture, libc::SIGTERM);
        let (status, lines, stderr) = finish_fixture(fixture);
        assert!(status.success(), "{engine:?} {status}: {stderr}");
        assert_eq!(lines, ["opening", "complete"]);
    }
}

#[test]
fn a_deadline_cuts_a_fifo_wait_without_fabricating_eof() {
    require_codegen();
    let dir = tempfile::tempdir().expect("FIFO directory");
    let (path, _keep_open) = open_fifo(dir.path(), "quiet");
    let source = r#"
import std.stream;
actor Reader {
    receive fn read() {
        let input = stream.open("PATH").expect("open");
        println("reading");
        let _ = input.recv();
        println("unexpected end");
    }
}
fn main() {
    let reader = spawn Reader;
    let _ = mailbox(reader).read();
}
"#
    .replace("PATH", path.to_str().expect("UTF-8 path"));
    let binary = compile_fixture(&source, dir.path(), 0);
    for driver in [&[][..], &[("HEW_DETERMINISTIC", "")]] {
        let env = [driver, &[("HEW_SHUTDOWN_WITHIN", "5ms")]].concat();
        let fixture = spawn_fixture_with_env(&binary, &env);
        wait_for_line(&fixture.lines, "reading");
        await_suspended(&fixture, "Reader#", "handler read: waiting on a stream");
        signal(&fixture, libc::SIGTERM);
        let (status, lines, stderr) = finish_fixture(fixture);
        assert_eq!(status.code(), Some(1), "{driver:?}: {status}: {stderr}");
        assert_eq!(lines, ["reading"]);
        assert!(
            stderr.contains("shutdown deadline (5ms) reached; cancelled 1 actor"),
            "{stderr}"
        );
    }
}

#[test]
fn close_preserves_a_parked_process_capture() {
    require_codegen();
    let dir = tempfile::tempdir().expect("capture directory");
    let path = create_fifo(dir.path(), "capture");
    let source = r#"
import std.os;
import std.process;

actor Reader {
    receive fn run() {
        let output = process.run("cat 'PATH'").expect("capture");
        assert(output.stdout == "before and after");
        println("captured");
    }
}

fn main() {
    // The signal must not end `main` before its wait.
    os.shutdown_signal().close();
    let reader = spawn Reader;
    let _ = mailbox(reader).run();
    println("ready");
    os.wait_for_shutdown();
    println("closed");
}
"#
    .replace("PATH", path.to_str().expect("UTF-8 path"));
    let binary = compile_fixture(&source, dir.path(), 0);
    let fixture = spawn_fixture(&binary);
    wait_for_line(&fixture.lines, "ready");
    let deadline = Instant::now() + PROCESS_TIMEOUT;
    let mut writer = loop {
        match std::fs::OpenOptions::new()
            .write(true)
            .custom_flags(libc::O_NONBLOCK)
            .open(&path)
        {
            Ok(writer) => break writer,
            Err(err) if err.raw_os_error() == Some(libc::ENXIO) && Instant::now() < deadline => {
                thread::yield_now();
            }
            Err(err) => panic!("opening the capture FIFO: {err}"),
        }
    };
    writer.write_all(b"before ").expect("prefix");
    // The capture selects over the child's two output streams.
    await_suspended(&fixture, "Reader#", "handler run: suspended");
    signal(&fixture, libc::SIGTERM);
    wait_for_line(&fixture.lines, "closed");
    writer.write_all(b"and after").expect("suffix");
    drop(writer);
    let (status, lines, stderr) = finish_fixture(fixture);
    assert!(status.success(), "{status}: {stderr}");
    assert_eq!(lines.last().map(String::as_str), Some("captured"));
}

#[test]
fn a_daemon_main_observes_signals_without_subscribing() {
    require_codegen();
    let source = r#"
import std.os;
fn main() {
    println("ready");
    os.wait_for_shutdown();
    os.wait_for_shutdown();
    println("closed");
}
"#;
    let dir = tempfile::tempdir().expect("daemon directory");
    let binary = compile_fixture(source, dir.path(), 0);
    for engine in [&[][..], &[("HEW_DETERMINISTIC", "")]] {
        for termination in [libc::SIGTERM, libc::SIGINT] {
            let fixture = spawn_fixture_with_env(&binary, engine);
            wait_for_line(&fixture.lines, "ready");
            signal(&fixture, libc::SIGQUIT);
            wait_for_line(
                &fixture.err_lines,
                "hew: main is running; 0 actors hold work",
            );
            signal(&fixture, termination);
            let (status, stdout, stderr) = finish_fixture(fixture);
            if termination == libc::SIGINT {
                assert_eq!(status.signal(), Some(libc::SIGINT), "{engine:?}: {stderr}");
            } else {
                assert!(status.success(), "{engine:?}: {status}: {stderr}");
            }
            assert_eq!(stdout, ["ready", "closed"]);
            assert!(!stderr.contains("cannot finish"), "{stderr}");
        }
    }
}

/// Host wakes land at any moment, also while the driver looks for work: a read
/// answered just then is not a deadlock, in `main` or in an actor that outlives
/// it.
#[test]
fn a_host_wake_is_never_missed() {
    const ROUNDS: usize = 2000;
    require_codegen();
    let read = format!(
        r#"
fn answer(path: string) {{
    let input = stream.open(path).expect("open");
    for _ in 0..{ROUNDS} {{
        match input.recv() {{
            .Some(.Ok(_)) => println("pong"),
            .Some(.Err(error)) => panic(to_string(error)),
            .None => panic("ended"),
        }}
    }}
}}
"#
    );
    let in_main = format!(
        r#"import std.stream;
{read}
fn main() {{
    answer("PATH");
}}
"#
    );
    let in_actor = format!(
        r#"import std.stream;
{read}
actor Reader {{
    receive fn read(path: string) {{
        answer(path);
    }}
}}

fn main() {{
    let reader = spawn Reader;
    let _ = mailbox(reader).read("PATH");
}}
"#
    );
    for source in [in_main, in_actor] {
        let dir = tempfile::tempdir().expect("create FIFO directory");
        let (path, mut fifo) = open_fifo(dir.path(), "ping");
        let source = source.replace("PATH", path.to_str().expect("UTF-8 path"));
        let binary = compile_fixture(&source, dir.path(), 2);
        for env in [&[("HEW_DETERMINISTIC", "")][..], &[]] {
            let fixture = spawn_fixture_with_env(&binary, env);
            let mut answered = 0;
            while answered < ROUNDS {
                fifo.write_all(b"x").expect("write FIFO");
                if fixture.lines.recv_timeout(PROCESS_TIMEOUT).is_err() {
                    break;
                }
                answered += 1;
            }
            let (status, _, stderr) = finish_fixture(fixture);
            assert_eq!(answered, ROUNDS, "{env:?}: {status} {stderr}");
            assert!(status.success(), "{env:?}: {status} {stderr}");
            assert!(stderr.is_empty(), "{env:?}: {stderr}");
        }
    }
}

/// A library's accept ends like a TCP one, in `main` and in an actor, and one
/// that begins after the request is refused the same way.
#[test]
fn a_request_ends_a_library_accept() {
    require_codegen();
    for (module, listen) in [
        ("net.http.server", r#"server.listen("127.0.0.1:0")"#),
        ("net.quic", r#"quic.new_server("127.0.0.1:0", .SelfSigned)"#),
    ] {
        let (_, name) = module.rsplit_once('.').expect("a nested module");
        let accept = r#"
    match LISTENER.accept() {
        .Ok(_) => println("ACCEPTED"),
        .Err(net.NetError.Cancelled(_)) => println("CANCELLED"),
        .Err(error) => println(f"FAILED:{error}"),
    }
"#;
        let main = format!(
            r#"
import std.net;
import std.{module};

actor Idle {{
    receive fn ping() {{}}
    #[on(stop)]
    fn stopped() {{ println("STOPPED"); }}
}}

fn main() {{
    let idle = spawn Idle;
    let _ = idle.ping();
    let listener = {listen}.expect("listen");
    println("READY");
{accept}
}}
"#
        )
        .replace("LISTENER", "listener");
        let in_actor = format!(
            r#"
import std.net;
import std.{module};

actor Server {{
    let listener: {name}.{handle};
    receive fn run() {{
        println("READY");
{accept}
    }}
    #[on(stop)]
    fn stopped() {{ println("STOPPED"); }}
}}

fn main() {{
    let listener = {listen}.expect("listen");
    let server = spawn Server {{ listener: listener }};
    let _ = mailbox(server).run();
}}
"#,
            handle = if name == "server" {
                "Server"
            } else {
                "QUICEndpoint"
            },
        )
        .replace("LISTENER", "listener");
        for source in [main, in_actor] {
            let (status, stdout, stderr) = run_until_signalled(&source, 0);
            assert_eq!(
                stdout,
                ["READY", "CANCELLED", "STOPPED"],
                "{module}: {stderr}"
            );
            assert!(status.success(), "{module} exited {status}: {stderr}");
        }
    }
}

/// A reader attached to a connection can still wake the program: waiting for
/// what it delivers is not a stall.
#[test]
fn an_attached_reader_can_wake_the_program() {
    require_codegen();
    let server = r#"
import std.io;
import std.net.websocket;

fn main() {
    let listener = websocket.listen("127.0.0.1:0").expect("listen");
    println(f"PORT {listener.port()}");
    let conn = listener.accept().expect("accept");
    let _ = io.read_line();
    conn.send(.Text("hello")).expect("send");
    let _ = io.read_line();
    conn.close();
}
"#;
    let client = r#"
import std.io;
import std.net.websocket;
import std.stream;

actor Receiver {
    let out: Sink<string>;
    receive fn on_message(text: string) { let _ = out.send(text); }
    receive fn on_close() {}
}

actor Consumer {
    let input: Stream<string>;
    receive fn go() {
        match input.recv() {
            .Some(text) => println(text),
            .None => println("ended"),
        }
    }
}

actor Keeper {
    let conn: websocket.Conn;
    let receiver: Receiver;
    receive fn go() { conn.attach(receiver); }
}

fn main() {
    let port = io.read_line().expect("a line").expect("the port");
    let conn = websocket.connect(f"ws://127.0.0.1:{port}/", websocket.options()).expect("connect");
    let (out, input): (Sink<string>, Stream<string>) = stream.pipe(4).expect("pipe");
    let receiver = spawn Receiver { out: out };
    let consumer = spawn Consumer { input: input };
    let keeper = spawn Keeper { conn: conn, receiver: receiver };
    let _ = keeper.go();
    let _ = mailbox(consumer).go();
    println("MAIN_DONE");
}
"#;
    let dir = tempfile::tempdir().expect("create attached-reader directory");
    std::fs::create_dir_all(dir.path().join("server")).expect("create server directory");
    let server = compile_fixture(server, &dir.path().join("server"), 0);
    let client = compile_fixture(client, dir.path(), 0);
    let mut server = spawn_fixture(&server);
    let port = wait_for_line(&server.lines, "PORT ");
    let port = port.trim_start_matches("PORT ").to_owned();
    let mut client = spawn_fixture(&client);
    let tell = |fixture: &mut RunningFixture, line: &str| {
        let stdin = fixture.child.0.stdin.as_mut().expect("fixture stdin");
        writeln!(stdin, "{line}").expect("write fixture stdin");
    };
    tell(&mut client, &port);
    wait_for_line(&client.lines, "MAIN_DONE");
    let only_consumer =
        |actors: &[String]| actors.len() == 1 && actors[0].starts_with("hew:   Consumer#");
    // Keeper's reply reaches main before its turn ends, so a report can still
    // find it running.
    let deadline = Instant::now() + PROCESS_TIMEOUT;
    loop {
        let actors = await_main_returned(&client);
        if only_consumer(&actors) {
            break;
        }
        assert!(
            Instant::now() < deadline,
            "Keeper kept holding the program: {actors:?}"
        );
    }
    // A second report is the program's end loop finding it held open.
    let actors = await_main_returned(&client);
    assert!(only_consumer(&actors), "{actors:?}");
    tell(&mut server, "send");
    wait_for_line(&client.lines, "hello");
    let (status, _stdout, stderr) = finish_fixture(client);
    assert!(status.success(), "{status} {stderr}");
    assert!(!stderr.contains("cannot finish"), "{stderr}");
    tell(&mut server, "close");
    let (status, _stdout, stderr) = finish_fixture(server);
    assert!(status.success(), "{status} {stderr}");
}

/// A running node can still wake the program: a peer may deliver to it. Once it
/// has shut down it wakes nothing.
#[test]
fn only_a_running_node_can_wake_the_program() {
    require_codegen();
    let dir = tempfile::tempdir().expect("create node directory");
    let key = dir.path().join("node.key");
    let source = |after: &str| {
        format!(
            r#"
import std.stream;

actor Consumer {{
    let input: Stream<i64>;
    let _out: Sink<i64>;
    receive fn go() {{
        match input.recv() {{
            .Some(item) => println(f"{{item}}"),
            .None => println("ended"),
        }}
    }}
}}

fn main() {{
    let config = NodeConfig {{ listen: ["quic://127.0.0.1:0"], key: "{key}", cluster: "", seeds: [] }};
    match Node.start(config) {{
        .Ok(_) => {{}}
        .Err(_) => panic("node start failed"),
    }}
    let (out, input): (Sink<i64>, Stream<i64>) = stream.pipe(1).expect("pipe");
    let consumer = spawn Consumer {{ input: input, _out: out }};
    let _ = mailbox(consumer).go();
    {after}
    println("MAIN_DONE");
}}
"#,
            key = key.display()
        )
    };
    let running = compile_fixture(&source(""), dir.path(), 0);
    let fixture = spawn_fixture_with_env(&running, &[("HEW_SHUTDOWN_WITHIN", "0s")]);
    wait_for_line(&fixture.lines, "MAIN_DONE");
    // Two reports in a row are the program's end loop finding it held open.
    let mut waits = 0;
    while waits < 2 {
        let actors = await_main_returned(&fixture);
        waits = if actors.len() == 1
            && actors[0].starts_with("hew:   Consumer#")
            && actors[0].ends_with(" handler go: waiting on a stream")
        {
            waits + 1
        } else {
            0
        };
    }
    signal(&fixture, libc::SIGTERM);
    let (status, stdout, stderr) = finish_fixture(fixture);
    assert_eq!(status.code(), Some(1), "{status} {stderr}");
    assert!(
        stderr.contains("shutdown deadline (0s) reached"),
        "{stderr}"
    );
    assert_eq!(stdout, ["MAIN_DONE"], "{stderr}");
    assert!(!stderr.contains("cannot finish"), "{stderr}");

    let shut = compile_fixture(&source("Node.shutdown();"), dir.path(), 0);
    let (status, stdout, stderr) = finish_fixture(spawn_fixture(&shut));
    assert_eq!(status.code(), Some(1), "{status} {stderr}");
    assert_eq!(stdout, ["MAIN_DONE"], "{stderr}");
    assert!(
        stderr.starts_with("hew: program cannot finish: 1 actor waits"),
        "{stderr}"
    );
}

/// What holds a program open is named even when no actor does: a crashed child
/// whose restart is armed. It no longer does once a signal asks for the stop.
#[test]
fn a_report_names_the_restart_that_holds_the_program() {
    require_codegen();
    let source = r#"
import std.restart;

actor Fragile {
    receive fn crash() { panic("fragile"); }
}

supervisor Tree {
    backoff: restart.exponential(initial: 1h, maximum: 2h);
    child fragile: Fragile;
}

fn main() {
    let tree = spawn Tree;
    let _ = tree.fragile.crash();
    println("MAIN_DONE");
}
"#;
    let dir = tempfile::tempdir().expect("create backoff directory");
    let binary = compile_fixture(source, dir.path(), 0);
    let fixture = spawn_fixture(&binary);
    wait_for_line(&fixture.lines, "MAIN_DONE");
    // The supervisor arms the restart on a turn of its own.
    loop {
        signal(&fixture, libc::SIGQUIT);
        let heading = wait_for_line(&fixture.err_lines, "hew: main ");
        if heading.contains("held open by 1 actor") {
            let line = wait_for_line(&fixture.err_lines, "hew:   ");
            if line.ends_with("/fragile: restart pending") {
                break;
            }
        }
    }
    signal(&fixture, libc::SIGTERM);
    let (status, _stdout, stderr) = finish_fixture(fixture);
    assert_eq!(status.code(), Some(1), "{status} {stderr}");
}

/// A program that only reads standard input ends at a signal. A restart delay
/// does not change that, whether or not the operator set a deadline.
#[test]
fn a_signal_ends_a_read_of_stdin_beside_a_restart_delay() {
    require_codegen();
    let source = r#"
import std.io;
import std.restart;

actor Fragile {
    receive fn crash() { panic("fragile"); }
}

actor Reader {
    receive fn read() {
        println("READING");
        let _ = io.read_line();
    }
}

supervisor Tree {
    backoff: restart.exponential(initial: 1h, maximum: 2h);
    child fragile: Fragile;
}

fn main() {
    let tree = spawn Tree;
    let reader = spawn Reader;
    let _ = tree.fragile.crash();
    let _ = mailbox(reader).read();
}
"#;
    let dir = tempfile::tempdir().expect("create stdin directory");
    let binary = compile_fixture(source, dir.path(), 0);
    for env in [vec![], vec![("HEW_SHUTDOWN_WITHIN", "1h")]] {
        let fixture = spawn_fixture_with_env(&binary, &env);
        wait_for_line(&fixture.lines, "READING");
        signal(&fixture, libc::SIGTERM);
        let (status, _stdout, stderr) = finish_fixture(fixture);
        assert_eq!(status.code(), Some(1), "{env:?} {status} {stderr}");
    }
}

/// A cut cancels `main` while it waits for the children it started: they are
/// cancelled and joined, its cleanup runs, and a failing cleanup is reported.
#[test]
fn a_cut_drains_mains_children_without_hiding_cleanup_failure() {
    require_codegen();
    for cleanup_fails in [false, true] {
        let source = format!(
            r#"import std.os;

actor Idle {{
    receive fn ping() {{}}
}}

fn wait() {{ sleep(60s); }}

fn main() {{
    let stop = os.shutdown_signal();
    stop.close();
    let idle = spawn Idle;
    let first = fork wait();
    let second = fork wait();
    defer {{
        println("RELEASED");
        if {cleanup_fails} {{ panic("shutdown cleanup failed"); }}
    }}
    println("READY");
}}
"#
        );
        for opt_level in [0, 2] {
            let dir = tempfile::tempdir().expect("create signal fixture directory");
            let binary = compile_fixture(&source, dir.path(), opt_level);
            let fixture = spawn_fixture_with_env(&binary, &[("HEW_SHUTDOWN_WITHIN", "100ms")]);
            wait_for_line(&fixture.lines, "READY");
            signal(&fixture, libc::SIGTERM);
            let (status, stdout, stderr) = finish_fixture(fixture);
            assert_eq!(status.code(), Some(1), "O{opt_level}: {status}: {stderr}");
            assert_eq!(
                stdout.iter().filter(|line| *line == "RELEASED").count(),
                1,
                "{stdout:?}"
            );
            assert!(
                stderr.contains(
                    "hew: shutdown deadline (100ms) reached; cancelled 0 actors\n\
                     hew:   main: suspended\n"
                ),
                "O{opt_level}: {stderr}"
            );
            assert_eq!(
                stderr.contains("shutdown cleanup failed"),
                cleanup_fails,
                "O{opt_level}: {stderr}"
            );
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
/// the default: the next request starts shutdown. A `main` that has held one
/// takes its own steps at the stop, so its calls still run.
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
    os.wait_for_shutdown();
    saver.tick().expect("tick after the request");
    println("SAVED");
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
        assert_eq!(stdout, ["READY", "SAVED"], "O{opt_level} {stderr}");
    }
}

/// A signal ends a `main` that keeps calling its actors or waits at a prompt.
/// What its deferred action and its resource then send still arrives.
#[test]
fn the_cleanup_of_a_main_that_a_signal_ends_can_send() {
    require_codegen();
    let source = r#"
import std.io;

actor Log {
    receive fn tick() {}

    receive fn note(name: string) {
        println(name);
    }
}

#[resource]
type Session {
    log: Log;
}

impl Session {
    fn close(consume self) {
        mailbox(self.log, on_full: .Reject).note("CLOSED").expect("the log takes it");
    }
}

fn main() {
    let log = spawn Log;
    let _session = Session { log: log };
    defer {
        mailbox(log, on_full: .Reject).note("DEFERRED").expect("the log takes it");
    }
    println("READY");
    loop {
        STEP
    }
}
"#;
    for step in [
        r#"log.tick().expect("tick"); sleep(1ms);"#,
        "let _ = io.read_line();",
    ] {
        let source = source.replace("STEP", step);
        for opt_level in [0, 2] {
            let (status, stdout, stderr) = run_until_signalled(&source, opt_level);
            assert!(status.success(), "O{opt_level} exited {status}: {stderr}");
            assert_eq!(
                stdout,
                ["READY", "DEFERRED", "CLOSED"],
                "O{opt_level} {step} {stderr}"
            );
        }
    }
}

/// A signal at a prompt cancels `main` at once. The deadline still bounds what
/// the cleanup of `main` starts.
#[test]
fn the_deadline_cuts_what_cleanup_at_a_prompt_starts() {
    require_codegen();
    let source = r#"
import std.io;

actor Log {
    receive fn note() {
        println("NOTED");
        sleep(1h);
        println("LATE");
    }
}

fn main() {
    let log = spawn Log;
    defer { mailbox(log, on_full: .Reject).note().expect("note"); }
    println("READY");
    let _ = io.read_line();
}
"#;
    let dir = support::tempdir();
    let binary = compile_fixture(source, dir.path(), 0);
    let fixture = spawn_fixture_with_env(&binary, &[("HEW_SHUTDOWN_WITHIN", "1s")]);
    wait_for_line(&fixture.lines, "READY");
    let pid = i32::try_from(fixture.child.0.id()).expect("child PID fits pid_t");
    // SAFETY: this live child belongs to the test.
    assert_eq!(unsafe { libc::kill(pid, libc::SIGTERM) }, 0);
    let (status, stdout, stderr) = finish_fixture(fixture);
    assert_eq!(status.code(), Some(1), "{stderr}");
    assert_eq!(stdout, ["READY", "NOTED"], "{stderr}");
    assert!(
        stderr.contains("shutdown deadline (1s) reached; cancelled 1 actor"),
        "{stderr}"
    );
}

/// A `for` loop over a listener's incoming stream ends when shutdown closes
/// listener admission; it never traps or fabricates a connection.
#[test]
fn signal_shutdown_ends_a_listener_incoming_loop() {
    require_codegen();
    let source = r#"
import std.net;

actor Server {
    receive fn serve() {
        let listener = net.listen("127.0.0.1:0").expect("listen");
        var served = 0;
        println("READY");
        for conn in listener.incoming() {
            served += 1;
            conn.close();
        }
        println(f"ENDED:{served}");
    }
}

fn main() {
    let server = spawn Server;
    server.serve().expect("serve");
    println("UNREACHABLE");
}
"#;
    for opt_level in [0, 2] {
        let (status, stdout, stderr) = run_until_signalled(source, opt_level);
        assert!(status.success(), "O{opt_level} exited {status}: {stderr}");
        assert_eq!(stdout, ["READY", "ENDED:0"], "O{opt_level} {stderr}");
    }
}

/// A signal that finds `main` in a `spawn` whose `init` waits ends the
/// `init`. `main` waits for the unfinished actor to go, and then ends too.
#[test]
fn signal_shutdown_ends_a_spawn_whose_init_waits() {
    require_codegen();
    let source = r#"
actor Slow {
    let ready: i64;
    init() {
        println("READY");
        sleep(1h);
        ready = 1;
    }
    receive fn get() -> i64 { ready }
}

fn main() {
    defer println("cleanup");
    let slow = spawn Slow;
    println(f"UNREACHABLE {slow.get():?}");
}
"#;
    for opt_level in [0, 2] {
        let (status, stdout, stderr) = run_until_signalled(source, opt_level);
        assert!(status.success(), "O{opt_level} exited {status}: {stderr}");
        assert_eq!(stdout, ["READY", "cleanup"], "O{opt_level} {stderr}");
    }
}

/// More clients than the process has descriptors for: `incoming()` says so
/// once, keeps its listener, and serves again when clients leave.
#[test]
fn an_http_server_outlasts_running_out_of_descriptors() {
    require_codegen();
    let dir = support::tempdir();
    let source = r#"
import std.net;
import std.net.http.server as http;

fn main() fails net.NetError {
    let server = http.listen("127.0.0.1:0")?;
    println(f"port {server.port()}");
    for request in server.incoming() {
        request.respond(200, "served")?;
    }
    println("stopped");
}
"#;
    let binary = compile_fixture(source, dir.path(), 0);
    let mut command = Command::new("sh");
    command
        .args(["-c", "ulimit -n 64 && exec \"$0\""])
        .arg(&binary);
    let mut fixture = spawn_command(command);
    let port = wait_for_line(&fixture.lines, "port ");
    let port: u16 = port["port ".len()..].parse().expect("the server's port");
    let connect = || TcpStream::connect(("127.0.0.1", port)).expect("connect to the server");

    let idle: Vec<_> = (0..80).map(|_| connect()).collect();
    wait_for_line(&fixture.err_lines, "hew: the HTTP server cannot take");
    assert!(
        fixture.child.0.try_wait().expect("poll server").is_none(),
        "the server ended when it ran out of descriptors"
    );
    drop(idle);

    let mut client = connect();
    client
        .set_read_timeout(Some(PROCESS_TIMEOUT))
        .expect("bound the reply");
    client
        .write_all(b"GET / HTTP/1.1\r\nHost: localhost\r\nConnection: close\r\n\r\n")
        .expect("send a request");
    let mut reply = String::new();
    client.read_to_string(&mut reply).expect("read the reply");
    assert!(reply.starts_with("HTTP/1.1 200"), "{reply}");
    assert!(reply.ends_with("served"), "{reply}");

    signal(&fixture, libc::SIGTERM);
    let (status, stdout, stderr) = finish_fixture(fixture);
    assert_eq!(status.code(), Some(0), "{stderr}");
    assert_eq!(stdout.last().map(String::as_str), Some("stopped"));
    assert_eq!(stderr.matches("cannot take").count(), 1, "{stderr}");
}
