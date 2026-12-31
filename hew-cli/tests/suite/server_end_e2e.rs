//! Servers end cleanly on a termination request while clients are connected
//! (HEW-SPEC-2026 §5.9.3, §5.9.7).

#![cfg(unix)]

use crate::support;

use std::io::{BufRead, BufReader, Read, Write};
use std::net::{TcpListener, TcpStream};
use std::os::fd::AsRawFd;
use std::path::{Path, PathBuf};
use std::process::{Child, ChildStderr, ChildStdout, Command, ExitStatus, Stdio};
use std::sync::mpsc;
use std::thread;
use std::time::{Duration, Instant};

use support::{describe_output, hew_binary, repo_root, require_codegen};

const TIMEOUT: Duration = Duration::from_secs(12);

/// The §5.9.7 server.
const SERVER: &str = r#"
import std.fs;
import std.net;
import std.os;
import std.stream.{Sink, Stream};

actor Session {
    let input: Stream<Result<bytes, fs.IoError>>;
    let output: Sink<bytes>;

    receive fn serve() {
        var open = true;
        while open {
            let next: Option<Result<bytes, fs.IoError>> = select {
                _ from os.wait_for_shutdown() => .None,
                chunk from input.recv() => chunk,
            };
            match next {
                .Some(.Err(_)) => break,
                .Some(.Ok(request)) => {
                    let _ = output.send(request);
                }
                .None => {
                    open = false;
                }
            }
        }
        output.finish();
        stop(self);
    }

    #[on(stop)]
    fn stopped() {
        println("session stopped");
    }
}

fn main() {
    let listener = net.listen("127.0.0.1:0").expect("listen");
    println(f"PORT {listener.local_port()}");
    for conn in listener.incoming() {
        let (input, output) = conn.split();
        let session = spawn Session { input: input, output: output };
        let _ = mailbox(session).serve();
    }
    shutdown(within: 25s);
}
"#;

fn build(source: &Path, dir: &Path, opt_level: u8) -> PathBuf {
    let binary = hew_testutil::compiled_binary_path(dir, "server");
    let built = Command::new(hew_binary())
        .args(["build", "-o"])
        .arg(&binary)
        .arg(source)
        .args(["--opt-level", &opt_level.to_string()])
        .current_dir(repo_root())
        .output()
        .expect("invoke hew build");
    assert!(built.status.success(), "{}", describe_output(&built));
    binary
}

fn read_lines(stream: impl Read + Send + 'static) -> mpsc::Receiver<String> {
    let (lines, received) = mpsc::channel();
    thread::spawn(move || {
        for line in BufReader::new(stream).lines().map_while(Result::ok) {
            if lines.send(line).is_err() {
                return;
            }
        }
    });
    received
}

struct Server {
    child: Child,
    stdout: mpsc::Receiver<String>,
    stderr: mpsc::Receiver<String>,
}

impl Drop for Server {
    fn drop(&mut self) {
        let _ = self.child.kill();
        let _ = self.child.wait();
    }
}

impl Server {
    fn start(binary: &Path, args: &[&str]) -> Self {
        Self::start_with(binary, args, &[])
    }

    fn start_with(binary: &Path, args: &[&str], env: &[(&str, &str)]) -> Self {
        let mut child = Command::new(binary)
            .args(args)
            .env("HEW_ACTOR_LEAK_CHECK", "1")
            .envs(env.iter().copied())
            .stdin(Stdio::piped())
            .stdout(Stdio::piped())
            .stderr(Stdio::piped())
            .spawn()
            .expect("start the server");
        let stdout: ChildStdout = child.stdout.take().expect("piped stdout");
        let stderr: ChildStderr = child.stderr.take().expect("piped stderr");
        Self {
            child,
            stdout: read_lines(stdout),
            stderr: read_lines(stderr),
        }
    }

    fn signal(&self, signal: i32) {
        // SAFETY: the unreaped child reserves its process id.
        let sent = unsafe { libc::kill(self.child.id().cast_signed(), signal) };
        assert_eq!(sent, 0);
    }

    fn line(lines: &mpsc::Receiver<String>, what: &str) -> String {
        lines
            .recv_timeout(TIMEOUT)
            .unwrap_or_else(|error| panic!("no {what}: {error}"))
    }

    /// Wait for a line of output that starts with `prefix`, and answer the rest.
    fn output(&self, prefix: &str) -> String {
        loop {
            if let Some(rest) = Self::line(&self.stdout, prefix).strip_prefix(prefix) {
                return rest.to_owned();
            }
        }
    }

    /// Wait until everything that holds the program is parked, `count` actors of
    /// type `name` among it: the held-open report says what each holder does.
    fn await_parked(&self, name: &str, count: usize) {
        let deadline = Instant::now() + TIMEOUT;
        loop {
            self.signal(libc::SIGQUIT);
            let heading = Self::line(&self.stderr, "held-open report");
            let held: usize = heading
                .split(' ')
                .find_map(|word| word.parse().ok())
                .unwrap_or_else(|| panic!("no count in {heading:?}"));
            let holders: Vec<String> = (0..held)
                .map(|_| Self::line(&self.stderr, "held-open line"))
                .collect();
            let parked = holders.iter().all(|holder| {
                holder
                    .split_once(": ")
                    .and_then(|(_, holder)| holder.split_once(": "))
                    .is_some_and(|(_, state)| {
                        !state.starts_with("running") && !state.starts_with("runnable")
                    })
            });
            let named = holders
                .iter()
                .filter(|holder| holder.starts_with(&format!("hew:   {name}")))
                .count();
            if parked && named == count {
                return;
            }
            assert!(Instant::now() < deadline, "never parked: {holders:?}");
        }
    }

    /// Ask the server to end, and answer how it did, with its remaining output.
    fn terminate(self) -> (ExitStatus, Vec<String>, Vec<String>) {
        self.signal(libc::SIGTERM);
        self.finish()
    }

    /// Wait for the server to end, and answer how it did, with its remaining
    /// output.
    fn finish(mut self) -> (ExitStatus, Vec<String>, Vec<String>) {
        let deadline = Instant::now() + TIMEOUT;
        let status = loop {
            if let Some(status) = self.child.try_wait().expect("poll the server") {
                break status;
            }
            assert!(Instant::now() < deadline, "the server did not end");
            thread::sleep(Duration::from_millis(10));
        };
        (
            status,
            self.stdout.iter().collect(),
            self.stderr.iter().collect(),
        )
    }
}

fn connect(port: &str) -> TcpStream {
    let client = TcpStream::connect(format!("127.0.0.1:{port}")).expect("connect");
    client.set_read_timeout(Some(TIMEOUT)).expect("set timeout");
    client
}

fn receive(client: &mut TcpStream) -> String {
    let mut buffer = [0; 256];
    let count = client.read(&mut buffer).expect("receive");
    String::from_utf8_lossy(&buffer[..count]).into_owned()
}

/// A server that ended cleanly reported only what it was finishing, if any of
/// it was still there to report.
fn assert_clean(status: ExitStatus, stderr: &[String], context: &str) {
    assert!(status.success(), "{context}: {status}: {stderr:?}");
    for (index, line) in stderr.iter().enumerate() {
        let expected = if index == 0 {
            "hew: stopping; finishing "
        } else {
            "hew:   "
        };
        assert!(line.starts_with(expected), "{context}: {stderr:?}");
    }
}

#[test]
fn the_specified_server_ends_cleanly_with_clients_connected() {
    require_codegen();
    let dir = support::tempdir();
    let source = dir.path().join("server.hew");
    std::fs::write(&source, SERVER).expect("write the server");
    for opt_level in [0, 2] {
        let server = Server::start(&build(&source, dir.path(), opt_level), &[]);
        let port = server.output("PORT ");
        // One client never sends; the other waits between two requests.
        let mut idle = connect(&port);
        let mut client = connect(&port);
        client.write_all(b"ping").expect("send a request");
        assert_eq!(receive(&mut client), "ping");
        server.await_parked("Session#", 2);
        let (status, stdout, stderr) = server.terminate();
        assert_clean(status, &stderr, &format!("O{opt_level}"));
        assert_eq!(stdout, ["session stopped", "session stopped"]);
        assert_eq!(receive(&mut idle), "", "the server closed the connection");
        assert_eq!(receive(&mut client), "");
    }
}

#[test]
fn the_chat_server_ends_cleanly_with_clients_connected() {
    require_codegen();
    let dir = support::tempdir();
    for opt_level in [0, 2] {
        let binary = build(
            &repo_root().join("examples/chat_server.hew"),
            dir.path(),
            opt_level,
        );
        let port = hew_testutil::port::reserve_loopback_port().to_string();
        let server = Server::start(&binary, &[&port]);
        server.output("Listening on ");
        let mut first = connect(&port);
        assert_eq!(receive(&mut first), "[server] welcome client-1");
        let mut second = connect(&port);
        assert_eq!(receive(&mut second), "[server] welcome client-2");
        first.write_all(b"hello").expect("send a message");
        assert_eq!(receive(&mut second), "client-1: hello");
        server.await_parked("ClientReader#", 2);
        let (status, mut stdout, stderr) = server.terminate();
        assert_clean(status, &stderr, &format!("O{opt_level}"));
        stdout.retain(|line| line.ends_with(" left the chat"));
        stdout.sort();
        assert_eq!(
            stdout,
            ["client-1 left the chat", "client-2 left the chat"],
            "O{opt_level}"
        );
    }
}

/// A `main` that serves requests itself answers the one it holds when the stop
/// arrives, and can save before it returns. `hold` returns only after Close,
/// so both later calls are new work.
#[test]
fn a_main_that_serves_finishes_its_request_and_saves() {
    require_codegen();
    let dir = support::tempdir();
    let source = dir.path().join("server.hew");
    std::fs::write(
        &source,
        r#"
import std.net.http.server;
import std.os;

actor Store {
    var served: i64 = 0;

    receive fn hold() {
        os.wait_for_shutdown();
    }

    receive fn get() -> string {
        served += 1;
        "stored"
    }

    receive fn save() -> i64 {
        served
    }
}

fn main() {
    let store = spawn Store;
    let requests = server.listen("127.0.0.1:0").expect("listen");
    println(f"PORT {requests.port()}");
    for request in requests.incoming() {
        println("REQUEST");
        store.hold().expect("hold");
        let body = store.get().expect("get");
        request.respond_text(200, body).expect("respond");
    }
    println(f"SAVED {store.save().expect("save")}");
}
"#,
    )
    .expect("write the server");
    for opt_level in [0, 2] {
        let binary = build(&source, dir.path(), opt_level);
        let server = Server::start(&binary, &[]);
        let mut client = connect(&server.output("PORT "));
        client
            .write_all(b"GET / HTTP/1.1\r\nHost: test\r\nConnection: close\r\n\r\n")
            .expect("send a request");
        server.output("REQUEST");
        let (status, stdout, stderr) = server.terminate();
        assert_clean(status, &stderr, &format!("O{opt_level}"));
        assert_eq!(stdout, ["SAVED 1"], "O{opt_level}");
        let mut response = String::new();
        client
            .read_to_string(&mut response)
            .expect("read the response");
        assert!(response.ends_with("stored"), "O{opt_level}: {response}");
    }
}

/// The body of a streamed response is a sink whose reader is the client.
#[test]
fn a_streamed_response_is_closed_when_its_client_leaves() {
    require_codegen();
    let dir = support::tempdir();
    let source = dir.path().join("stream.hew");
    std::fs::write(
        &source,
        r#"
import std.net.http.server as http;

actor Responder {
    receive fn serve() {
        let server = http.listen("127.0.0.1:0").expect("listen");
        println(f"PORT {server.port()}");
        let request = server.accept().expect("accept");
        let body = request.respond_stream(200, "text/plain").expect("respond");
        body.try_send("begun").expect("there is room for a first chunk");
        loop {
            match body.send("chunk") {
                .Ok(_) => {}
                .Err(.Closed) => {
                    println("closed");
                    return;
                }
                .Err(error) => panic(f"{error}"),
            }
        }
    }
}

fn main() {
    let responder = spawn Responder;
    let _ = mailbox(responder).serve();
}
"#,
    )
    .expect("write the server");
    for opt_level in [0, 2] {
        let server = Server::start(&build(&source, dir.path(), opt_level), &[]);
        let mut client = connect(&server.output("PORT "));
        client
            .write_all(b"GET / HTTP/1.1\r\nHost: localhost\r\n\r\n")
            .expect("request");
        assert!(receive(&mut client).starts_with("HTTP/1.1 200"));
        drop(client);
        let (status, stdout, stderr) = server.finish();
        assert!(status.success(), "O{opt_level}: {status}: {stderr:?}");
        assert_eq!(stdout, ["closed"], "O{opt_level}: {stderr:?}");
    }
}

/// [`each_program`], for an HTTP server.
fn each_server(
    name: &str,
    source: &str,
    env: &[(&str, &str)],
    check: impl Fn(Server, TcpStream, &str),
) {
    let source = format!("import std.net.http.server as http;\nimport std.stream;\n{source}");
    each_program(name, &source, env, check);
}

/// Run a program that serves one client, built at both levels, with and
/// without the deterministic driver.
fn each_program(
    name: &str,
    source: &str,
    env: &[(&str, &str)],
    check: impl Fn(Server, TcpStream, &str),
) {
    require_codegen();
    let dir = support::tempdir();
    let path = dir.path().join("server.hew");
    std::fs::write(&path, source).expect("write the server");
    for opt_level in [0, 2] {
        let binary = build(&path, dir.path(), opt_level);
        for driver in [&[][..], &[("HEW_DETERMINISTIC", "seed=1")]] {
            let env = [env, driver].concat();
            let server = Server::start_with(&binary, &[], &env);
            let client = connect(&server.output("PORT "));
            check(server, client, &format!("{name}, O{opt_level}, {env:?}"));
        }
    }
}

const GET: &[u8] = b"GET / HTTP/1.1\r\nHost: localhost\r\n\r\n";

/// Read a chunked response as far as it goes: the size of its body, and
/// whether the body's end arrived.
fn read_body(client: TcpStream) -> (usize, bool) {
    read_rest(&mut begin_body(client))
}

/// Read a response up to its body.
fn begin_body(client: TcpStream) -> BufReader<TcpStream> {
    let mut client = BufReader::new(client);
    let mut line = String::new();
    while line != "\r\n" {
        line.clear();
        assert_ne!(client.read_line(&mut line).expect("response head"), 0);
    }
    client
}

/// Read one chunk of a body: its size, zero for the body's end, or `None` when
/// the connection ends first.
fn read_chunk(client: &mut impl BufRead) -> Option<usize> {
    let mut line = String::new();
    if client.read_line(&mut line).expect("chunk size") == 0 {
        return None;
    }
    let size = usize::from_str_radix(line.trim_end(), 16).expect("chunk size");
    let mut content = vec![0; size + 2];
    client.read_exact(&mut content).ok().map(|()| size)
}

fn read_rest(client: &mut impl BufRead) -> (usize, bool) {
    let mut size = 0;
    while let Some(chunk) = read_chunk(client) {
        if chunk == 0 {
            return (size, true);
        }
        size += chunk;
    }
    (size, false)
}

/// More than the system's buffers for one connection hold.
const LARGE: &str = r#"
const CHUNKS: i64 = 40;

fn chunk() -> string {
    "0123456789abcdef".repeat(1 << 15)
}

fn send_all(body: Sink<string>) {
    for i in 0..CHUNKS {
        body.send(chunk()).expect("there is room for all of them");
    }
}
"#;
const LARGE_SIZE: usize = 40 << 19;

#[test]
fn a_finished_response_is_delivered_whole() {
    // Who owns the server as it ends, and how the program ends.
    let cases = [
        (
            "an actor returns",
            r#"
actor Responder {
    receive fn serve() {
        let server = http.listen("127.0.0.1:0").expect("listen");
        println(f"PORT {server.port()}");
        let request = server.accept().expect("accept");
        let body = request.respond_stream(200, "text/plain").expect("respond");
        send_all(body);
        println("sent");
        body.finish();
        println("delivered");
    }
}

fn main() {
    let responder = spawn Responder;
    let _ = mailbox(responder).serve();
}
"#,
        ),
        (
            "main returns, and the sink is released at the end of its scope",
            r#"
fn main() {
    let server = http.listen("127.0.0.1:0").expect("listen");
    println(f"PORT {server.port()}");
    let request = server.accept().expect("accept");
    defer println("delivered");
    let body = request.respond_stream(200, "text/plain").expect("respond");
    send_all(body);
    println("sent");
}
"#,
        ),
        (
            "the server closes before the response ends",
            r#"
fn main() {
    let server = http.listen("127.0.0.1:0").expect("listen");
    println(f"PORT {server.port()}");
    let request = server.accept().expect("accept");
    let body = request.respond_stream(200, "text/plain").expect("respond");
    server.close();
    send_all(body);
    println("sent");
    body.close();
    println("delivered");
}
"#,
        ),
        (
            "a request arrives while the response is being taken",
            r#"
actor Responder {
    receive fn serve() {
        let server = http.listen("127.0.0.1:0").expect("listen");
        println(f"PORT {server.port()}");
        let request = server.accept().expect("accept");
        let body = request.respond_stream(200, "text/plain").expect("respond");
        send_all(body);
        shutdown();
        println("sent");
        body.finish();
        println("delivered");
    }
}

fn main() {
    let responder = spawn Responder;
    let _ = mailbox(responder).serve();
}
"#,
        ),
    ];
    for (name, source) in cases {
        each_server(
            name,
            &format!("{LARGE}{source}"),
            &[],
            |server, mut client, context| {
                client.write_all(GET).expect("request");
                server.output("sent");
                assert_eq!(read_body(client), (LARGE_SIZE, true), "{context}");
                let (status, stdout, stderr) = server.finish();
                assert!(status.success(), "{context}: {status}: {stderr:?}");
                assert_eq!(stdout, ["delivered"], "{context}");
                assert!(stderr.is_empty(), "{context}: {stderr:?}");
            },
        );
    }
}

#[test]
fn a_response_copied_from_a_stream_is_delivered_whole() {
    each_server(
        "forward",
        &format!(
            r#"
{LARGE}
actor Responder {{
    receive fn serve() {{
        let server = http.listen("127.0.0.1:0").expect("listen");
        println(f"PORT {{server.port()}}");
        let request = server.accept().expect("accept");
        let body = request.respond_stream(200, "text/plain").expect("respond");
        let (items, source): (Sink<string>, Stream<string>) = stream.pipe(4 * CHUNKS).expect("pipe");
        for i in 0..4 {{
            send_all(items);
        }}
        items.close();
        println("forwarding");
        for item in source {{
            body.send(item).expect("send");
        }}
        body.finish();
        println("delivered");
    }}
}}

fn main() {{
    let responder = spawn Responder;
    let _ = mailbox(responder).serve();
}}
"#
        ),
        &[],
        |server, mut client, context| {
            client.write_all(GET).expect("request");
            server.output("forwarding");
            // The client takes nothing, so a send waits for it.
            server.await_parked("Responder#", 1);
            server.signal(libc::SIGTERM);
            // The client takes nothing, so this work is there to report.
            Server::line(&server.stderr, "stopping line");
            assert_eq!(read_body(client), (4 * LARGE_SIZE, true), "{context}");
            let (status, stdout, stderr) = server.finish();
            assert!(status.success(), "{context}: {status}: {stderr:?}");
            assert_eq!(stdout, ["delivered"], "{context}");
        },
    );
}

/// Run a server whose response is left unfinished after it printed `begun`.
/// With `stopping`, the line its report must hold, it is asked to end.
fn check_unfinished(
    name: &str,
    source: &str,
    env: &[(&str, &str)],
    stopping: Option<&str>,
    stdout: &[&str],
    exit: i32,
) {
    let source = format!("import std.io;\n{source}");
    each_server(name, &source, env, |mut server, mut client, context| {
        client.write_all(GET).expect("request");
        server.output("begun");
        // The response is written by the runtime after `send` returns, so a
        // program that ends at once may end before its first bytes leave.
        // Hold the program until the client has the head and first chunk;
        // what the test checks is that nothing after them arrives whole.
        let mut response = begin_body(client);
        assert_eq!(read_chunk(&mut response), Some(5), "{context}: first chunk");
        writeln!(server.child.stdin.as_mut().expect("stdin"), "go").expect("release program");
        if stopping.is_some() {
            server.await_parked("Responder#", 1);
            server.signal(libc::SIGTERM);
        }
        let (_, ended) = read_rest(&mut response);
        assert!(!ended, "{context}: the response ended");
        let (status, output, stderr) = server.finish();
        assert_eq!(output, stdout, "{context}: {stderr:?}");
        assert!(
            stopping.is_none_or(|line| stderr.iter().any(|reported| reported == line)),
            "{context}: {status}: {stderr:?}"
        );
        assert_eq!(status.code(), Some(exit), "{context}: {stderr:?}");
    });
}

/// A program whose actor begins a response and goes on with `rest`.
fn responder(rest: &str) -> String {
    format!(
        r#"
fn request_count() -> i64 {{ 1 }}

actor Responder {{
    receive fn serve() {{
        let server = http.listen("127.0.0.1:0").expect("listen");
        println(f"PORT {{server.port()}}");
        let request = server.accept().expect("accept");
        let body = request.respond_stream(200, "text/plain").expect("respond");
        body.send("begun").expect("send");
        println("begun");
        io.read_line().expect("go");
        {rest}
    }}
}}

actor Idle {{
    receive fn start() {{}}
    #[on(stop)]
    fn stopped() {{
        println("idle stopped");
    }}
}}

fn main() {{
    let idle = spawn Idle;
    idle.start().expect("start");
    let responder = spawn Responder;
    let _ = mailbox(responder).serve();
}}
"#
    )
}

/// The cut closes the connection; the idle actor still stops in order.
#[test]
fn a_cut_turn_leaves_its_response_unfinished() {
    check_unfinished(
        "a turn is cut",
        &responder(
            r#"
        let (_out, input): (Sink<i64>, Stream<i64>) = stream.pipe(1).expect("pipe");
        let _ = input.recv();
        body.finish();
"#,
        ),
        &[("HEW_SHUTDOWN_WITHIN", "50ms")],
        Some("hew: shutdown deadline (50ms) reached; cancelled 1 actor"),
        &["idle stopped"],
        1,
    );
}

#[test]
fn a_crash_leaves_its_response_unfinished() {
    check_unfinished(
        "a turn panics",
        &responder(r#"if request_count() == 1 { panic("boom"); } body.finish();"#),
        &[],
        None,
        &["idle stopped"],
        1,
    );
    check_unfinished(
        "main panics",
        r#"
fn main() {
    let server = http.listen("127.0.0.1:0").expect("listen");
    println(f"PORT {server.port()}");
    let request = server.accept().expect("accept");
    let body = request.respond_stream(200, "text/plain").expect("respond");
    body.send("begun").expect("send");
    println("begun");
    io.read_line().expect("go");
    panic("boom");
}
"#,
        &[],
        None,
        &[],
        1,
    );
}

#[test]
fn a_request_body_and_response_finish_across_close() {
    each_server(
        "request body across Close",
        r#"
import std.os;

actor Reader {
    receive fn serve() {
        let server = http.listen("127.0.0.1:0").expect("listen");
        println(f"PORT {server.port()}");
        let request = server.accept().expect("accept");
        println("reading");
        let text = request.body("").expect("whole body");
        assert(text == "abcdef");
        request.respond_text(200, text).expect("respond");
        match server.accept() {
            .Err(.Cancelled(_)) => println("no more requests"),
            _ => panic("admitted another request"),
        }
    }
}

fn main() {
    let reader = spawn Reader;
    let _ = mailbox(reader).serve();
    os.wait_for_shutdown();
    println("closed");
}
"#,
        &[],
        |server, mut client, context| {
            client
                .write_all(b"POST / HTTP/1.1\r\nHost: localhost\r\nContent-Length: 6\r\n\r\nabc")
                .expect("send half a request");
            server.output("reading");
            server.await_parked("Reader#", 1);
            server.signal(libc::SIGTERM);
            server.output("closed");
            client.write_all(b"def").expect("send the rest");
            let mut response = String::new();
            client
                .read_to_string(&mut response)
                .expect("read through EOF");
            let (head, body) = response.split_once("\r\n\r\n").expect("HTTP head");
            assert!(head.starts_with("HTTP/1.1 200"), "{context}: {head}");
            assert!(
                head.lines()
                    .any(|line| line.eq_ignore_ascii_case("connection: close")),
                "{context}: {head}"
            );
            assert_eq!(body, "abcdef", "{context}");
            let (status, stdout, stderr) = server.finish();
            assert_clean(status, &stderr, context);
            assert_eq!(stdout, ["no more requests"], "{context}");
        },
    );
}

#[test]
fn close_releases_an_idle_keep_alive_while_the_program_still_has_work() {
    each_server(
        "idle keep-alive",
        r#"
import std.io;
import std.os;
fn main() {
    let listener = http.listen("127.0.0.1:0").expect("listen");
    println(f"PORT {listener.port()}");
    let request = listener.accept().expect("request");
    request.respond_text(200, "ok").expect("response");
    os.wait_for_shutdown();
    println("closed");
    io.read_line().expect("release");
    listener.close();
}
"#,
        &[],
        |mut server, mut client, context| {
            client.write_all(GET).expect("request");
            let mut response = begin_body(client);
            let mut body = [0; 2];
            response.read_exact(&mut body).expect("first response");
            assert_eq!(&body, b"ok");
            server.signal(libc::SIGTERM);
            server.output("closed");
            assert!(
                response.fill_buf().expect("connection closed").is_empty(),
                "{context}"
            );
            writeln!(server.child.stdin.as_mut().expect("stdin"), "done").expect("release program");
            let (status, _, stderr) = server.finish();
            assert_clean(status, &stderr, context);
        },
    );
}

/// Send a short masked client frame. Reading its Pong proves that the
/// server has parsed every preceding fragment.
fn write_frame(client: &mut TcpStream, opcode: u8, data: &[u8]) {
    let mask = [1, 2, 3, 4];
    let mut frame = vec![
        opcode,
        0x80 | u8::try_from(data.len()).expect("short frame"),
    ];
    frame.extend_from_slice(&mask);
    frame.extend(data.iter().enumerate().map(|(i, byte)| byte ^ mask[i % 4]));
    client.write_all(&frame).expect("client frame");
}

fn read_frame(reader: &mut impl Read) -> (u8, Vec<u8>) {
    let mut head = [0; 2];
    reader.read_exact(&mut head).expect("server frame header");
    assert!(head[1] < 126, "short unmasked server frame");
    let mut payload = vec![0; usize::from(head[1])];
    reader
        .read_exact(&mut payload)
        .expect("server frame payload");
    (head[0], payload)
}

#[test]
fn websocket_close_respects_the_message_boundary() {
    for fragmented in [false, true] {
        each_program(
            "WebSocket Close",
            r#"
import std.os;
import std.net.websocket;
actor Reader {
    receive fn serve() {
        let server = websocket.listen("127.0.0.1:0").expect("listen");
        println(f"PORT {server.port()}");
        let conn = server.accept().expect("upgrade");
        while let .Some(msg) = conn.recv().expect("receive") {
            match msg {
                .Text(text) => println(text),
                .Binary(_) => panic("unexpected binary message"),
            }
        }
    }
}
fn main() {
    let reader = spawn Reader;
    let _ = mailbox(reader).serve();
    os.wait_for_shutdown();
    println("closed");
}
"#,
            &[],
            |server, mut client, context| {
                client.write_all(b"GET / HTTP/1.1\r\nHost: localhost\r\nUpgrade: websocket\r\nConnection: Upgrade\r\nSec-WebSocket-Key: AAAAAAAAAAAAAAAAAAAAAA==\r\nSec-WebSocket-Version: 13\r\n\r\n").expect("upgrade");
                let mut reader = begin_body(client);
                if fragmented {
                    write_frame(reader.get_mut(), 0x01, b"part ");
                }
                write_frame(reader.get_mut(), 0x89, b"sync");
                assert_eq!(read_frame(&mut reader), (0x8a, b"sync".to_vec()));
                server.signal(libc::SIGTERM);
                server.output("closed");
                if fragmented {
                    write_frame(reader.get_mut(), 0x80, b"two");
                    server.output("part two");
                }
                let (op, _) = read_frame(&mut reader);
                assert_eq!(op, 0x88, "{context}");
                // A server may have already released its end after writing Close.
                drop(reader);
                let (status, _, stderr) = server.finish();
                assert_clean(status, &stderr, context);
            },
        );
    }
}

#[test]
fn socket_reads_deliver_the_same_bytes_across_close() {
    each_program(
        "TCP transfer",
        r#"
import std.net;
import std.os;
actor Reader {
    receive fn serve() {
        let server = net.listen("127.0.0.1:0").expect("listen");
        println(f"PORT {server.local_port()}");
        let conn = server.accept().expect("accept");
        let (input, output) = conn.split();
        let lines = input.lines();
        assert(lines.recv().expect("first").expect("read succeeded") == "first");
        println("reading");
        assert(lines.recv().expect("split").expect("read succeeded") == "before and after");
        os.wait_for_shutdown();
        assert(lines.recv().expect("later").expect("read succeeded") == "later");
        assert(lines.recv().is_none());
        output.send(b"complete").expect("write");
    }
}
fn main() {
    let reader = spawn Reader;
    let _ = mailbox(reader).serve();
    os.wait_for_shutdown();
    println("closed");
}
"#,
        &[],
        |server, mut client, context| {
            client.write_all(b"first\nbefore ").expect("prefix");
            server.output("reading");
            server.await_parked("Reader#", 1);
            server.signal(libc::SIGTERM);
            server.output("closed");
            client.write_all(b"and after\nlater\n").expect("suffix");
            client.shutdown(std::net::Shutdown::Write).expect("EOF");
            let mut reply = String::new();
            client.read_to_string(&mut reply).expect("reply");
            assert_eq!(reply, "complete");
            let (status, _, stderr) = server.finish();
            assert_clean(status, &stderr, context);
        },
    );
}

#[test]
fn close_preserves_an_in_flight_client_request() {
    require_codegen();
    let dir = support::tempdir();
    let source = dir.path().join("client.hew");
    std::fs::write(
        &source,
        r#"
import std.net.http.client;
import std.os;

fn announce() {
    os.wait_for_shutdown();
    println("closed");
}

fn main() {
    fork announce();
    let url = os.args()[1];
    println(client.get_string(url).expect("response"));
}
"#,
    )
    .expect("write client");
    for opt in [0, 2] {
        let binary = build(&source, dir.path(), opt);
        for engine in [&[][..], &[("HEW_DETERMINISTIC", "")]] {
            let listener = TcpListener::bind("127.0.0.1:0").expect("listen");
            let url = format!("http://{}/", listener.local_addr().expect("address"));
            let child = Server::start_with(&binary, &[&url], engine);
            let mut ready = libc::pollfd {
                fd: listener.as_raw_fd(),
                events: libc::POLLIN,
                revents: 0,
            };
            // SAFETY: ready describes a live listener and is writable for one entry.
            let accepted = unsafe {
                libc::poll(
                    &raw mut ready,
                    1,
                    i32::try_from(TIMEOUT.as_millis()).unwrap(),
                )
            };
            assert_eq!(accepted, 1, "HTTP client did not connect: {engine:?}");
            let mut connection = listener.accept().expect("client connected").0;
            support::http_canned::drain_http_request(&mut connection);
            connection
                .write_all(b"HTTP/1.1 200 OK\r\nContent-Length: 6\r\n\r\nabc")
                .expect("start response");
            child.signal(libc::SIGTERM);
            child.output("closed");
            connection.write_all(b"def").expect("finish response");
            let (status, stdout, stderr) = child.finish();
            assert_clean(status, &stderr, &url);
            assert_eq!(stdout, ["abcdef"]);
        }
    }
}

/// A module whose waits hold no thread, what begins a wait for a client, and
/// the wait.
const LIBRARY_WAITS: [(&str, &str, &str, &str); 2] = [
    (
        "http.server",
        "import std.net.http.server as http;\n",
        r#"
        let server = http.listen("127.0.0.1:0").expect("listen");
        println(f"PORT {server.port()}");
        let request = server.accept().expect("accept");
"#,
        r#"let _ = request.body("");"#,
    ),
    (
        "http.client",
        "import std.net;\nimport std.net.http.client;\n",
        r#"
        let listener = net.listen("127.0.0.1:0").expect("listen");
        println(f"PORT {listener.local_port()}");
        let _accepted = listener.accept().expect("accept");
"#,
        r#"let _ = client.get("http://SILENT/");"#,
    ),
];

/// A program whose actor is still waiting when its deadline arrives.
fn waiter(imports: &str, begin: &str, wait: &str) -> String {
    format!(
        r#"
{imports}
actor Waiter {{
    receive fn serve() {{
        {begin}
        println("waiting");
        {wait}
        println("unexpected completion");
    }}
}}

actor Idle {{
    receive fn start() {{}}
    #[on(stop)]
    fn stopped() {{
        println("idle stopped");
    }}
}}

fn main() {{
    let idle = spawn Idle;
    idle.start().expect("start");
    let waiter = spawn Waiter;
    let _ = mailbox(waiter).serve();
}}
"#
    )
}

/// A wait that begins once a request took effect is cut like any other.
#[test]
fn a_deadline_cuts_waits_on_a_library() {
    // A server outside the program: one inside it would refuse at the stop.
    let silent = std::net::TcpListener::bind("127.0.0.1:0").expect("listen");
    let address = silent.local_addr().expect("address").to_string();
    for (name, imports, begin, wait) in LIBRARY_WAITS {
        let source = waiter(imports, begin, &wait.replace("SILENT", &address));
        let env = [("HEW_SHUTDOWN_WITHIN", "50ms")];
        each_program(name, &source, &env, |server, mut client, context| {
            client
                .write_all(b"GET / HTTP/1.1\r\nHost: localhost\r\nContent-Length: 3\r\n\r\n")
                .expect("request");
            server.output("waiting");
            server.await_parked("Waiter#", 1);
            let (status, stdout, stderr) = server.terminate();
            assert_eq!(status.code(), Some(1), "{context}: {stderr:?}");
            assert_eq!(stdout, ["idle stopped"], "{context}: {stderr:?}");
            let report = "hew: shutdown deadline (50ms) reached; cancelled 1 actor";
            assert!(
                stderr.iter().any(|line| line == report),
                "{context}: {stderr:?}"
            );
        });
    }
}

/// A listener that leaves connection attempts unanswered, as its queue is full.
#[cfg(target_os = "linux")]
fn unanswering_listener() -> (std::net::TcpListener, Vec<TcpStream>) {
    let listener = std::net::TcpListener::bind("127.0.0.1:0").expect("listen");
    // SAFETY: the descriptor is a live listener.
    assert_eq!(unsafe { libc::listen(listener.as_raw_fd(), 0) }, 0);
    let address = listener.local_addr().expect("address");
    let mut queued = Vec::new();
    while let Ok(client) = TcpStream::connect_timeout(&address, Duration::from_millis(100)) {
        queued.push(client);
    }
    (listener, queued)
}

/// The full listen queue keeps connect pending across Close. Accepting those
/// queued connections then makes room for the original attempt to complete.
#[cfg(target_os = "linux")]
#[test]
fn close_preserves_a_pending_connect() {
    require_codegen();
    let dir = support::tempdir();
    let source = dir.path().join("connect.hew");
    std::fs::write(
        &source,
        r#"
import std.net;
import std.os;
actor Connector {
    receive fn run(address: string) {
        println("connecting");
        let conn = net.connect(address).expect("admitted connect");
        conn.send(b"connected").expect("send");
        println("complete");
    }
}
fn main() {
    let connector = spawn Connector;
    let _ = mailbox(connector).run(os.args()[1]);
    os.wait_for_shutdown();
    println("closed");
}
"#,
    )
    .expect("write connector");
    for opt in [0, 2] {
        let binary = build(&source, dir.path(), opt);
        for engine in [&[][..], &[("HEW_DETERMINISTIC", "")]] {
            let (listener, queued) = unanswering_listener();
            let address = listener.local_addr().expect("address").to_string();
            let connector = Server::start_with(&binary, &[&address], engine);
            connector.output("connecting");
            connector.await_parked("Connector#", 1);
            connector.signal(libc::SIGTERM);
            connector.output("closed");
            for _ in queued {
                drop(listener.accept().expect("release queued connection"));
            }
            let (status, stdout, stderr) = connector.finish();
            assert_clean(status, &stderr, &address);
            assert_eq!(stdout, ["complete"]);
            let mut text = String::new();
            listener
                .accept()
                .expect("admitted peer")
                .0
                .read_to_string(&mut text)
                .expect("payload");
            assert_eq!(text, "connected");
        }
    }
}

/// An attempt that nothing answers holds no thread a cut needs.
#[cfg(target_os = "linux")]
#[test]
fn a_deadline_cuts_a_connection_attempt() {
    let (unanswering, _queued) = unanswering_listener();
    let source = waiter(
        "import std.net;\n",
        r#"
        let listener = net.listen("127.0.0.1:0").expect("listen");
        println(f"PORT {listener.local_port()}");
"#,
        &format!(
            r#"let _ = net.connect("{}");"#,
            unanswering.local_addr().expect("address")
        ),
    );
    let env = [("HEW_SHUTDOWN_WITHIN", "50ms")];
    each_program("net.connect", &source, &env, |server, _client, context| {
        server.output("waiting");
        server.await_parked("Waiter#", 1);
        let (status, stdout, stderr) = server.terminate();
        assert_eq!(status.code(), Some(1), "{context}: {stderr:?}");
        assert_eq!(stdout, ["idle stopped"], "{context}: {stderr:?}");
    });
}
