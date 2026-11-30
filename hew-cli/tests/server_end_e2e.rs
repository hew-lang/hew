//! Servers end cleanly on a termination request while clients are connected
//! (HEW-SPEC-2026 §5.9.3, §5.9.7).

#![cfg(unix)]

mod support;

use std::io::{BufRead, BufReader, Read, Write};
use std::net::{TcpListener, TcpStream};
use std::path::{Path, PathBuf};
use std::process::{Child, ChildStderr, ChildStdout, Command, ExitStatus, Stdio};
use std::sync::mpsc;
use std::thread;
use std::time::{Duration, Instant};

use support::{describe_output, hew_binary, repo_root, require_codegen};

const TIMEOUT: Duration = Duration::from_secs(12);

/// The request `shutdown(within: 25s)` makes, as the runtime's embedders spell
/// it.
const REQUEST: &str = r#"
extern "C" {
    fn hew_shutdown_request(within_ns: i64, code: i32, has_code: bool);
}

fn request_within(deadline: duration) {
    unsafe { hew_shutdown_request(deadline.nanos(), 0, false) };
}
"#;

/// The §5.9.7 server.
const SERVER: &str = r#"
import std.net;
import std.stream.{Sink, Stream};

actor Session {
    let input: Stream<bytes>;
    let output: Sink<bytes>;

    receive fn serve() {
        var open = true;
        while open {
            match input.recv() {
                .Some(request) => {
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
        let _ = mailbox(session, on_full: .Wait).serve();
    }
    request_within(25s);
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
        let mut child = Command::new(binary)
            .args(args)
            .env("HEW_ACTOR_LEAK_CHECK", "1")
            .stdin(Stdio::null())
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

    /// Wait until the only work is `count` actors of type `name`, all of them
    /// parked: the held-open report says what holds the program and what each
    /// holder does.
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
                    .strip_prefix("hew:   ")
                    .and_then(|holder| holder.split_once(": "))
                    .is_some_and(|(actor, state)| {
                        actor.starts_with(name)
                            && !state.starts_with("running")
                            && !state.starts_with("runnable")
                    })
            });
            if parked && holders.len() == count {
                return;
            }
            assert!(Instant::now() < deadline, "never parked: {holders:?}");
        }
    }

    /// Ask the server to end, and answer how it did, with its remaining output.
    fn terminate(mut self) -> (ExitStatus, Vec<String>, Vec<String>) {
        self.signal(libc::SIGTERM);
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

/// A server that ended cleanly reported only what it was finishing.
fn assert_clean(status: ExitStatus, stderr: &[String], context: &str) {
    assert!(status.success(), "{context}: {status}: {stderr:?}");
    assert!(
        stderr[0].starts_with("hew: stopping; finishing "),
        "{context}: {stderr:?}"
    );
    assert!(
        stderr[1..].iter().all(|line| line.starts_with("hew:   ")),
        "{context}: {stderr:?}"
    );
}

#[test]
fn the_specified_server_ends_cleanly_with_clients_connected() {
    require_codegen();
    let dir = support::tempdir();
    let source = dir.path().join("server.hew");
    std::fs::write(&source, format!("{SERVER}{REQUEST}")).expect("write the server");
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
        let port = TcpListener::bind("127.0.0.1:0")
            .and_then(|listener| listener.local_addr())
            .expect("choose a port")
            .port()
            .to_string();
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
        let mut server = Server::start(&build(&source, dir.path(), opt_level), &[]);
        let mut client = connect(&server.output("PORT "));
        client
            .write_all(b"GET / HTTP/1.1\r\nHost: localhost\r\n\r\n")
            .expect("request");
        assert!(receive(&mut client).starts_with("HTTP/1.1 200"));
        drop(client);
        assert_eq!(server.output("closed"), "");
        let status = server.child.wait().expect("the server ends");
        assert!(status.success(), "O{opt_level}: {status}");
    }
}
