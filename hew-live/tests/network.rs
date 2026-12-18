#![cfg(all(feature = "component", not(target_arch = "wasm32")))]

//! The editor protocol reaches ordinary authenticated Hew node services.

use std::io::{BufRead, BufReader, Read, Write};
use std::path::{Path, PathBuf};
use std::process::{Child, Command, Stdio};
use std::sync::mpsc;
use std::time::Duration;

use serde_json::{json, Value};
use sha2::{Digest, Sha256};

fn environment(name: &str) -> PathBuf {
    std::env::var_os(name).map_or_else(
        || panic!("{name} must be set by make test-live-network"),
        PathBuf::from,
    )
}

fn runtime() -> PathBuf {
    // Cargo emits the shared runtime as `hew_native`; only staged SDKs
    // rename it to `libhew`. Match the Makefile's `LIVE_SDK_RUNTIME`.
    environment("HEW_LIVE_RUNTIME_DIR").join(format!(
        "{}hew_native{}",
        std::env::consts::DLL_PREFIX,
        std::env::consts::DLL_SUFFIX
    ))
}

fn transport(directory: &Path, compiler: &Path) -> PathBuf {
    let module = directory.join("transport");
    run(companion()
        .arg("prepare-transport")
        .arg("--compiler")
        .arg(compiler)
        .arg("--runtime")
        .arg(runtime())
        .arg("--output")
        .arg(&module));
    module
}

fn run(command: &mut Command) -> String {
    let output = command.output().expect("run SDK command");
    assert!(
        output.status.success(),
        "{command:?}: {}{}",
        String::from_utf8_lossy(&output.stdout),
        String::from_utf8_lossy(&output.stderr)
    );
    String::from_utf8(output.stdout).unwrap().trim().to_owned()
}

fn companion() -> Command {
    Command::new(env!("CARGO_BIN_EXE_hew-live-node"))
}

struct Process(Child);
impl Drop for Process {
    fn drop(&mut self) {
        let _ = self.0.kill();
        let _ = self.0.wait();
    }
}

impl Process {
    fn finish(mut self) {
        drop(self.0.stdin.take());
        let deadline = std::time::Instant::now() + Duration::from_secs(20);
        loop {
            if let Some(status) = self.0.try_wait().unwrap() {
                assert!(status.success(), "{status}");
                break;
            }
            assert!(
                std::time::Instant::now() < deadline,
                "node shutdown timed out"
            );
            std::thread::sleep(Duration::from_millis(10));
        }
    }
}

struct Editor {
    process: Process,
    replies: mpsc::Receiver<String>,
}
impl Editor {
    /// Send one verbatim protocol line and return its decoded reply.
    fn raw(&mut self, line: &[u8]) -> Value {
        let stdin = self.process.0.stdin.as_mut().unwrap();
        stdin.write_all(line).unwrap();
        stdin.write_all(b"\n").unwrap();
        stdin.flush().unwrap();
        let line = self
            .replies
            .recv_timeout(Duration::from_secs(90))
            .expect("editor reply to a malformed request");
        serde_json::from_str(&line).expect("stdout must contain only JSON replies")
    }

    fn request(&mut self, mut request: Value, success: bool) -> Value {
        request["id"] = json!(42);
        writeln!(self.process.0.stdin.as_mut().unwrap(), "{request}").unwrap();
        self.process.0.stdin.as_mut().unwrap().flush().unwrap();
        let line = self
            .replies
            .recv_timeout(Duration::from_secs(90))
            .expect("editor reply");
        let reply: Value =
            serde_json::from_str(&line).expect("stdout must contain only JSON replies");
        assert_eq!(reply["id"], 42);
        assert_eq!(reply["ok"], success, "{reply}");
        if success {
            reply["result"].clone()
        } else {
            reply["error"].clone()
        }
    }
}

fn peer(compiler: &Path, directory: &Path, name: &str) -> String {
    let public = run(Command::new(compiler)
        .args(["node", "identity", "--format", "json", "--key"])
        .arg(directory.join(format!("{name}.key"))));
    let record: Value = serde_json::from_str(&public).unwrap();
    run(Command::new(compiler)
        .args(["node", "admit", "--authority"])
        .arg(directory.join("authority.key"))
        .arg("--credential")
        .arg(record["credential"].as_str().unwrap())
        .arg("--output")
        .arg(directory.join(format!("{name}.enrollment"))));
    record["node_id"].as_str().unwrap().to_owned()
}

fn node(directory: &Path, module: &Path, name: &str, address: &str) -> Command {
    configure_node(companion(), directory, module, name, address)
}

fn configure_node(
    mut command: Command,
    directory: &Path,
    module: &Path,
    name: &str,
    address: &str,
) -> Command {
    command
        .env("HEW_LISTEN", format!("quic://{address}"))
        .env("HEW_NODE_KEY", directory.join(format!("{name}.key")))
        .env(
            "HEW_NODE_CLUSTER",
            directory.join(format!("{name}.enrollment")),
        )
        .env("HEW_NODE_SEEDS", "[]")
        .env("HEW_LIVE_NODE_MODULE", module)
        .env("HEW_LIVE_RUNTIME", runtime())
        .stdin(Stdio::piped());
    command
}

fn server(directory: &Path, module: &Path, client_id: &str, address: &str) -> Process {
    observed_server(directory, module, client_id, address, None)
}

fn observed_server(
    directory: &Path,
    module: &Path,
    client_id: &str,
    address: &str,
    observe: Option<&str>,
) -> Process {
    let mut command = node(directory, module, "server", address);
    command.env_remove("HEW_PPROF");
    if let Some(observe) = observe {
        command.env("HEW_PPROF", observe);
    }
    command
        .args(["serve", "--allow-peer", client_id, "--cache"])
        .arg(directory.join("cache"));
    spawn_server(&mut command).0
}

fn spawn_server(command: &mut Command) -> (Process, mpsc::Receiver<String>) {
    let mut process = Process(
        command
            .stdout(Stdio::null())
            .stderr(Stdio::piped())
            .spawn()
            .unwrap(),
    );
    let stderr = process.0.stderr.take().unwrap();
    let (send, receive) = mpsc::channel();
    std::thread::spawn(move || {
        for line in BufReader::new(stderr).lines() {
            let line = line.unwrap();
            eprintln!("{line}");
            let _ = send.send(line);
        }
    });
    loop {
        let line = receive
            .recv_timeout(Duration::from_secs(15))
            .expect("server startup");
        if line.starts_with("node started;") {
            break;
        }
    }
    (process, receive)
}

fn editor(directory: &Path, module: &Path, server_id: &str, address: &str) -> Editor {
    let mut process = Process(
        node(directory, module, "client", "127.0.0.1:0")
            .args([
                "attach",
                "--endpoint",
                &format!("quic://{address}"),
                "--node",
                server_id,
            ])
            .stdout(Stdio::piped())
            .stderr(Stdio::inherit())
            .spawn()
            .unwrap(),
    );
    let stdout = process.0.stdout.take().unwrap();
    let (send, replies) = mpsc::channel();
    std::thread::spawn(move || {
        for line in BufReader::new(stdout).lines() {
            if send.send(line.unwrap()).is_err() {
                break;
            }
        }
    });
    Editor { process, replies }
}

fn observe_events(address: &str) -> Vec<Value> {
    let mut events = Vec::new();
    let mut target = "/api/traces?limit=256".to_owned();
    // Freeze the upper bound from the first response. The running node
    // continues to emit events while this reader follows the cursor.
    let mut through = None;
    let mut after = 0;
    loop {
        let mut stream = std::net::TcpStream::connect(address).unwrap();
        stream
            .set_read_timeout(Some(Duration::from_secs(5)))
            .unwrap();
        write!(
            stream,
            "GET {target} HTTP/1.1\r\nHost: {address}\r\nConnection: close\r\n\r\n"
        )
        .unwrap();
        let mut response = String::new();
        stream.read_to_string(&mut response).unwrap();
        assert!(response.starts_with("HTTP/1.1 200"), "{response}");
        let body: Value = serde_json::from_str(response.split_once("\r\n\r\n").unwrap().1).unwrap();
        let batch = &body["data"];
        let counter = |key: &str| batch[key].as_str().unwrap().parse::<u64>().unwrap();
        let last = *through.get_or_insert_with(|| counter("next_sequence") - 1);
        let cursor = counter("next_cursor");
        assert_eq!(batch["overrun"], Value::Null, "trace overrun after {after}");
        events.extend(
            batch["events"]
                .as_array()
                .unwrap()
                .iter()
                .take_while(|event| {
                    event["sequence"].as_str().unwrap().parse::<u64>().unwrap() <= last
                })
                .cloned(),
        );
        if cursor >= last {
            return events;
        }
        assert!(
            cursor > after && batch["has_more"] == true,
            "trace stalled after {after}"
        );
        after = cursor;
        target = format!(
            "/api/traces?limit=256&stream_id={}&after={cursor}",
            batch["stream_id"].as_str().unwrap(),
        );
    }
}

fn verify_preview(client: &mut Editor, active_digest: &Value, observe: &str) {
    let source = Path::new(env!("CARGO_MANIFEST_DIR")).join("tests/fixtures/preview_router.hew");
    let digest =
        client.request(json!({"op":"build_prepare", "source":source}), true)["digest"].clone();
    let mut preview = json!({"state":{"accepted":41}, "input":{"source":"private-preview-source", "body":"private-preview-body"}, "fixtures":[
        {"Destination":{"source":"private-preview-source", "result":{"Ok":"private-preview-destination"}}},
        {"Emit":{"message":{"destination":"private-preview-destination", "body":"private-preview-body"}, "result":{"Ok":null}}}
    ]});
    let result = client.request(
        json!({"op":"preview", "digest":digest, "preview":preview, "within_ms":10000}),
        true,
    );
    assert_eq!(result["accepted"], true);
    assert_eq!(result["cleanup_complete"], true);
    assert_eq!(result["used_fixtures"], 2);
    assert!(result["needs_input"].is_null());
    preview["fixtures"] = json!([]);
    let missing = client.request(
        json!({"op":"preview", "digest":digest, "preview":preview, "within_ms":10000}),
        true,
    );
    assert!(missing["accepted"].is_null());
    assert!(missing["needs_input"].is_string());
    assert_eq!(missing["cleanup_complete"], false);
    let status = client.request(json!({"op":"status"}), true);
    assert_eq!(status["epoch"], 2);
    assert_eq!(&status["digest"], active_digest);
    let events = observe_events(observe);
    let encoded = serde_json::to_string(&events).unwrap();
    assert!(!encoded.contains("private-preview-body"));
    assert!(!encoded.contains("private-preview-source"));
    let metadata: Vec<_> = events
        .iter()
        .filter_map(|event| event.get("live_execution"))
        .filter(|value| !value.is_null())
        .collect();
    assert!(
        metadata.iter().any(|event| event["mode"] == "preview"
            && event["phase"] == "completed"
            && event["code_id"] == digest
            && event["coverage"] == "explicit_services"
            && !event["invocation_id"].is_null()),
        "{metadata:?}"
    );
    assert!(
        metadata.iter().any(|event| event["mode"] == "production"
            && event["phase"] == "completed"
            && &event["code_id"] == active_digest
            && event["coverage"] == "metadata_only"),
        "{metadata:?}"
    );
}

fn verify_stale_jobs(client: &mut Editor, digest: &Value) {
    // Replacing the same bytes changes the epoch. Neither a stale observation
    // nor a different component at the current epoch may enter the guest.
    for (epoch, identity) in [(1, (*digest).clone()), (2, json!("00".repeat(32)))] {
        assert_eq!(
            client.request(
                json!({"op":"route_at", "epoch":epoch, "digest":identity, "source":"inbox", "body":"stale"}),
                true
            ),
            json!({"accepted":null})
        );
    }
    client.request(
        json!({"op":"route_at", "epoch":2, "digest":"", "source":"inbox", "body":"malformed"}),
        false,
    );
}

#[test]
fn a_matching_symbol_with_the_wrong_filter_parameters_is_refused_before_linking() {
    let dir = tempfile::tempdir().unwrap();
    let source = dir.path().join("wrong.hew");
    std::fs::write(
        &source,
        "pub fn apply(_source: i64, body: string) -> string { body }\n",
    )
    .unwrap();
    let output = dir.path().join("wrong.so");
    let error = hew_live::component::network::prepare_filter(
        &source,
        &environment("HEW_LIVE_COMPILER"),
        &runtime(),
        &output,
    )
    .unwrap_err();
    assert!(
        error
            .to_string()
            .contains("expected apply(source: string, body: string) -> string"),
        "{error}"
    );
    assert!(!output.exists());
}

#[test]
fn authenticated_source_replacement_retains_state_and_recovers_connection() {
    let directory = tempfile::tempdir().unwrap();
    let root = directory.path();
    let compiler = environment("HEW_LIVE_COMPILER");
    let module = transport(root, &compiler);
    run(Command::new(&compiler)
        .args(["node", "authority", "--key"])
        .arg(root.join("authority.key")));
    let server_id = peer(&compiler, root, "server");
    let client_id = peer(&compiler, root, "client");
    let socket = std::net::UdpSocket::bind("127.0.0.1:0").unwrap();
    let address = socket.local_addr().unwrap().to_string();
    drop(socket);
    let observe_listener = std::net::TcpListener::bind("127.0.0.1:0").unwrap();
    let observe = observe_listener.local_addr().unwrap().to_string();
    drop(observe_listener);
    let service = observed_server(root, &module, &client_id, &address, Some(&observe));
    let mut client = editor(root, &module, &server_id, &address);
    assert_eq!(client.request(json!({"op":"status"}), true)["epoch"], 0);
    // Malformed editor input fails only that request; the session survives.
    for (line, id) in [
        (&b"not json"[..], Value::Null),
        (&b"\xff\xfe"[..], Value::Null),
        (&br#"{"id":7,"op":"unknown"}"#[..], json!(7)),
        (
            &br#"{"id":"s","op":"replace","digest":"00"}"#[..],
            json!("s"),
        ),
    ] {
        let reply = client.raw(line);
        assert_eq!(reply["ok"], false, "{reply}");
        assert_eq!(reply["id"], id, "{reply}");
        assert!(
            reply["error"]
                .as_str()
                .unwrap()
                .starts_with("invalid request"),
            "{reply}"
        );
    }
    assert_eq!(client.request(json!({"op":"status"}), true)["epoch"], 0);
    let source = Path::new(env!("CARGO_MANIFEST_DIR")).join("tests/fixtures/router.hew");
    let digest =
        client.request(json!({"op":"build_prepare", "source":source}), true)["digest"].clone();
    assert_eq!(client.request(json!({"op":"status"}), true)["epoch"], 0);
    assert_eq!(
        client.request(
            json!({"op":"replace", "digest":digest, "predecessor":0, "within_ms":10000}),
            true
        )["epoch"],
        1
    );
    assert_eq!(
        client.request(
            json!({"op":"route", "source":"inbox", "body":"before"}),
            true
        )["accepted"],
        true
    );
    client.request(
        json!({"op":"replace", "digest":digest, "predecessor":0, "within_ms":10000}),
        false,
    );
    assert_eq!(client.request(json!({"op":"status"}), true)["epoch"], 1);
    let replacement = client.request(
        json!({"op":"replace", "digest":digest, "predecessor":1, "within_ms":10000}),
        true,
    );
    assert_eq!(replacement["epoch"], 2);
    assert_eq!(replacement["accepted"], 1);
    verify_stale_jobs(&mut client, &digest);
    verify_preview(&mut client, &digest, &observe);
    client.process.finish();
    let mut client = editor(root, &module, &server_id, &address);
    assert_eq!(client.request(json!({"op":"status"}), true)["epoch"], 2);
    assert_eq!(
        client.request(
            json!({"op":"route_at", "epoch":2, "digest":digest, "source":"inbox", "body":"after reconnect"}),
            true
        )["accepted"],
        true
    );
    let next = client.request(
        json!({"op":"replace", "digest":digest, "predecessor":2, "within_ms":10000}),
        true,
    );
    assert_eq!(next["accepted"], 2, "only the two admitted calls ran");
    client.process.finish();
    service.finish();
    // The same immutable bytes remain usable after the host process restarts.
    let service = server(root, &module, &client_id, &address);
    let mut client = editor(root, &module, &server_id, &address);
    assert_eq!(
        client.request(
            json!({"op":"replace", "digest":digest, "predecessor":0, "within_ms":10000}),
            true
        )["epoch"],
        1
    );
    client.process.finish();
    service.finish();
    // A grant watcher with no connected peer must also stop cleanly.
    server(root, &module, &client_id, &address).finish();
}

fn expect_delivery(events: &mpsc::Receiver<String>, destination: &str, body: &str) {
    loop {
        let line = events
            .recv_timeout(Duration::from_secs(10))
            .expect("destination delivery");
        if let Ok(event) = serde_json::from_str::<Value>(&line) {
            if event["event"] == "delivery" {
                assert_eq!(event["destination"], destination);
                assert_eq!(event["body"], body);
                break;
            }
        }
    }
}

fn install(client: &mut Editor, component: &Path) -> Value {
    let digest =
        client.request(json!({"op":"prepare", "component":component}), true)["digest"].clone();
    assert_eq!(
        client.request(
            json!({"op":"replace", "digest":digest, "predecessor":0, "within_ms":10000}),
            true
        )["epoch"],
        1
    );
    digest
}

fn deliver(client: &mut Editor, events: &mpsc::Receiver<String>, destination: &str, body: &str) {
    assert_eq!(
        client.request(json!({"op":"route", "source":"inbox", "body":body}), true)["accepted"],
        true
    );
    expect_delivery(events, destination, body);
}

#[test]
fn one_portable_source_uses_two_nodes_destination_grants() {
    let directory = tempfile::tempdir().unwrap();
    let root = directory.path();
    let compiler = environment("HEW_LIVE_COMPILER");
    let module = transport(root, &compiler);
    run(Command::new(&compiler)
        .args(["node", "authority", "--key"])
        .arg(root.join("authority.key")));
    let west_id = peer(&compiler, root, "west");
    let east_id = peer(&compiler, root, "east");
    let client_id = peer(&compiler, root, "client");
    let west_socket = std::net::UdpSocket::bind("127.0.0.1:0").unwrap();
    let east_socket = std::net::UdpSocket::bind("127.0.0.1:0").unwrap();
    let west_address = west_socket.local_addr().unwrap().to_string();
    let east_address = east_socket.local_addr().unwrap().to_string();
    drop((west_socket, east_socket));
    let component = root.join("router.wasm");
    run(companion()
        .arg("build")
        .arg("--source")
        .arg(Path::new(env!("CARGO_MANIFEST_DIR")).join("tests/fixtures/preview_router.hew"))
        .arg("--output")
        .arg(&component));
    let serve = |name: &str, address: &str, prefix: &str| {
        spawn_server(
            node(root, &module, name, address)
                .env_remove("HEW_PPROF")
                .args([
                    "serve",
                    "--allow-peer",
                    &client_id,
                    "--destination-prefix",
                    prefix,
                    "--cache",
                ])
                .arg(root.join(format!("{name}-cache"))),
        )
    };
    let (west, west_events) = serve("west", &west_address, "west/");
    let (east, east_events) = serve("east", &east_address, "east/");
    let mut client = editor(root, &module, &west_id, &west_address);
    let digest = install(&mut client, &component);
    deliver(&mut client, &west_events, "west/inbox", "same source");
    client.process.finish();
    let mut client = editor(root, &module, &east_id, &east_address);
    assert_eq!(install(&mut client, &component), digest);
    deliver(&mut client, &east_events, "east/inbox", "same source");
    client.process.finish();
    // Installing the same candidate on the second node does not rebind the first.
    let mut client = editor(root, &module, &west_id, &west_address);
    assert_eq!(client.request(json!({"op":"status"}), true)["epoch"], 1);
    deliver(&mut client, &west_events, "west/inbox", "still west");
    client.process.finish();
    west.finish();
    east.finish();
}

#[test]
fn joining_peer_shares_a_function_with_the_running_node() {
    exercise_batch(
        "function_router.hew",
        "actor_router.hew",
        "north",
        ["north", "south"],
        ["north", "south"],
    );
}

#[test]
fn joining_peer_starts_a_fresh_actor_while_the_running_node_keeps_its_actor() {
    // Each process owns a sequence. Rejoining resets only the local one.
    exercise_batch(
        "actor_router.hew",
        "function_router.hew",
        "1:north",
        ["1:north", "2:south"],
        ["3:north", "4:south"],
    );
}

fn exercise_batch(source: &str, conflict: &str, local: &str, first: [&str; 2], second: [&str; 2]) {
    let directory = tempfile::tempdir().unwrap();
    let root = directory.path();
    let compiler = environment("HEW_LIVE_COMPILER");
    let module = transport(root, &compiler);
    run(Command::new(&compiler)
        .args(["node", "authority", "--key"])
        .arg(root.join("authority.key")));
    let server_id = peer(&compiler, root, "server");
    let client_id = peer(&compiler, root, "client");
    let address = std::net::UdpSocket::bind("127.0.0.1:0")
        .unwrap()
        .local_addr()
        .unwrap()
        .to_string();
    let (server, deliveries) = spawn_server(
        node(root, &module, "server", &address)
            .args(["serve", "--allow-peer", &client_id, "--cache"])
            .arg(root.join("cache")),
    );

    // The first node is already serving before the component exists.
    let build = |source: &str| {
        let file = root.join(source).with_extension("wasm");
        run(companion()
            .arg("build")
            .arg("--source")
            .arg(
                Path::new(env!("CARGO_MANIFEST_DIR"))
                    .join("examples/labels")
                    .join(source),
            )
            .arg("--output")
            .arg(&file));
        file
    };
    let component = build(source);
    let digest = hew_live::component::network::format_digest(
        Sha256::digest(std::fs::read(&component).unwrap()).into(),
    );
    let join = |file: &Path| {
        let mut command = configure_node(
            Command::new(environment("HEW_LIVE_JOINER")),
            root,
            &module,
            "client",
            "127.0.0.1:0",
        );
        command
            .args([
                "--endpoint",
                &format!("quic://{address}"),
                "--node",
                &server_id,
                "--component",
            ])
            .arg(file);
        command
    };
    let check = |uploaded: bool, remote: [&str; 2]| {
        let output = run(join(&component).args(["  NORTH  ", "  NORTH  ", " ", " ", " South "]));
        let replies: Vec<Value> = output
            .lines()
            .map(|line| serde_json::from_str(line).unwrap())
            .collect();
        assert_eq!(
            replies,
            [
                json!({"digest":digest, "uploaded":uploaded}),
                json!({"local":"sample-1", "body":local}),
                json!({"remote_accepted":true, "local_accepted":true}),
                json!({"remote_accepted":false, "local_accepted":false}),
                json!({"remote_accepted":true}),
            ]
        );
        expect_delivery(&deliveries, "sample-0", remote[0]);
        expect_delivery(&deliveries, "sample-4", remote[1]);
    };
    check(true, first);
    let other = build(conflict);
    let refusal = join(&other).arg("must not run").output().unwrap();
    assert!(!refusal.status.success());
    let error = String::from_utf8_lossy(&refusal.stderr);
    assert!(
        error.contains("peer already runs a different transform"),
        "{error}"
    );
    check(false, second);
    server.finish();
    for line in deliveries {
        if let Ok(event) = serde_json::from_str::<Value>(&line) {
            assert_ne!(event["event"], "delivery", "unexpected delivery: {event}");
        }
    }
}
