//! TCP source wrappers retain their checked ownership and exact native ABI.

use crate::support;

use std::process::Command;
use support::{describe_output, hew_binary, require_codegen, run_bounded_command, tempdir};

fn run_tcp(source: &str, expected: &str) {
    require_codegen();
    let dir = tempdir();
    let input = dir.path().join("tcp.hew");
    std::fs::write(&input, source).unwrap();
    for opt in ["0", "2"] {
        let binary = hew_testutil::compiled_binary_path(dir.path(), &format!("tcp-{opt}"));
        let mut build = Command::new(hew_binary());
        build
            .args(["build", crate::support::LINK])
            .arg(&input)
            .args(["--opt-level", opt, "-o"])
            .arg(&binary);
        let output = run_bounded_command(build, format!("build native TCP O{opt}"));
        assert!(output.status.success(), "{}", describe_output(&output));
        let mut run = Command::new(binary);
        // Sockets answer on the host clock.
        run.env("HEW_WORKERS", "1").env_remove("HEW_DETERMINISTIC");
        let output = run_bounded_command(run, format!("run native TCP O{opt}"));
        assert!(output.status.success(), "{}", describe_output(&output));
        assert_eq!(
            String::from_utf8_lossy(&output.stdout),
            expected,
            "{}",
            describe_output(&output)
        );
        assert!(output.stderr.is_empty(), "{}", describe_output(&output));
    }
}

#[test]
fn listener_borrows_preserve_ownership_and_both_close_paths_release_the_port() {
    run_tcp(
        &r#"
import std.net;

fn inspect(listener: net.Listener) -> i64 { listener.local_port() }
fn open_and_release() -> i64 {
    match net.listen("127.0.0.1:PORT") {
        .Ok(listener) => {
            let port = inspect(listener);
            println(listener.local_port() == port);
            port
        }
        .Err(_) => panic("listen failed"),
    }
}
fn main() {
    let port = open_and_release();
    let address = f"127.0.0.1:{port}";
    match net.listen(address) {
        .Ok(listener) => { listener.close(); println("explicit close"); }
        .Err(_) => panic("implicit close retained the port"),
    }
    match net.listen(address) {
        .Ok(listener) => println(listener.local_port() == port),
        .Err(_) => panic("explicit close retained the port"),
    }
}
"#
        .replace(
            "PORT",
            &hew_testutil::port::reserve_loopback_port().to_string(),
        ),
        "true\nexplicit close\ntrue\n",
    );
}

#[test]
fn listener_failure_cleanup_releases_the_port_and_invalid_addresses_are_values() {
    run_tcp(
        &r#"
import std.net;

fn main() {
    var port = 0;
    scope {
        match net.listen("127.0.0.1:PORT") {
            .Ok(listener) => {
                port = listener.local_port();
                panic("close before recovery");
            }
            .Err(_) => panic("listen failed"),
        }
    } handle failure { println("recovered"); };
    match net.listen(f"127.0.0.1:{port}") {
        .Ok(listener) => println(listener.local_port() == port),
        .Err(_) => panic("fault cleanup retained the port"),
    }
    match net.listen("127.0.0.1:0\0ignored") {
        .Ok(_) => panic("embedded NUL was truncated"),
        .Err(_) => println("invalid address"),
    }
}
"#
        .replace(
            "PORT",
            &hew_testutil::port::reserve_loopback_port().to_string(),
        ),
        "recovered\ntrue\ninvalid address\n",
    );
}

#[test]
fn connections_resume_with_owned_handles_and_ordinary_error_results() {
    run_tcp(
        r#"
import std.net;
fn main() {
    match net.listen("127.0.0.1:0") {
        .Ok(listener) => {
            let address = f"127.0.0.1:{listener.local_port()}";
            match net.connect(address) {
                .Ok(connection) => { connection.close(); println("connected"); }
                .Err(_) => panic("connect failed"),
            }
            listener.close();
            match net.connect(address) {
                .Ok(_) => panic("closed listener accepted a connection"),
                .Err(_) => println("refused"),
            }
        }
        .Err(_) => panic("listen failed"),
    }
    match net.connect("127.0.0.1:0\0ignored") {
        .Ok(_) => panic("invalid address accepted"),
        .Err(_) => println("invalid"),
    }
}
"#,
        "connected\nrefused\ninvalid\n",
    );
}

#[test]
fn timed_connections_execute_the_public_endpoint_parser() {
    run_tcp(
        r#"
import std.net;
fn main() {
    match net.listen("127.0.0.1:0") {
        .Ok(listener) => {
            let address = f"127.0.0.1:{listener.local_port()}";
            match net.connect(address, timeout: 0ns) {
                .Err(net.NetError.TimedOut(_)) => {}
                _ => panic("an expired connect must time out"),
            }
            let connection = net.connect(address, timeout: 1s).expect("timed connect");
            match listener.accept(timeout: 0ns) {
                .Err(net.NetError.TimedOut(_)) => {}
                _ => panic("an expired accept must leave the connection queued"),
            }
            let peer = listener.accept().expect("accept after timeout");
            match connection.send(b"x", timeout: 0ns) {
                .Err(SendError.WriteTimedOut(0)) => {}
                _ => panic("an expired send must commit zero bytes"),
            }
            connection.send(b"y").expect("send after timeout");
            connection.close();
            assert(peer.recv().expect("read").expect("one byte") == b"y");
            println("timed connect");
        }
        .Err(_) => panic("listen failed"),
    }
}
"#,
        "timed connect\n",
    );
}

#[test]
fn endpoint_text_operations_preserve_unicode_offsets_and_independent_values() {
    run_tcp(
        r#"
import std.string;
fn main() {
    let text = "雪ÉLAN:Ω";
    match text.find(":") { .Some(index) => println(index), .None => panic("missing colon"), }
    match text.find("missing") { .Some(_) => panic("false hit"), .None => println("absent"), }
    match text.find("") { .Some(index) => println(index), .None => panic("missing empty needle"), }
    println(text[1..5].to_lower());
    println(text.get(-10..1).is_none());
    println(text.get(99..100).is_none());
    println(text.contains("Ω"));
    println(text.contains("no"));
    println(text);
    match ("-9223372036854775808").to_int() { .Ok(value) => println(value), .Err(_) => panic("minimum rejected"), }
    match ("9223372036854775808").to_int() { .Ok(_) => panic("overflow accepted"), .Err(_) => println("overflow"), }
    match ("1雪").to_int() { .Ok(_) => panic("nondigit accepted"), .Err(_) => println("nondigit"), }
}
"#,
        "5\nabsent\n0\nélan\ntrue\ntrue\ntrue\nfalse\n雪ÉLAN:Ω\n-9223372036854775808\noverflow\nnondigit\n",
    );
}

#[test]
fn network_timeouts_require_explicit_duration_units() {
    let calls = [
        "net.connect(\"127.0.0.1:9\", timeout: TIME)",
        "conn.set_read_timeout(TIME)",
        "conn.set_write_timeout(TIME)",
        "dns.resolve(\"localhost\", timeout: TIME)",
        "dns.lookup_host(\"localhost\", timeout: TIME)",
        "client.get(\"https://example.com\", timeout: TIME)",
        "server.set_request_timeout(TIME)",
        "stream.recv(timeout: TIME)",
        "stream.send(b\"data\", timeout: TIME)",
    ];
    // Keep one call per line so an error on another API cannot satisfy this one.
    let imports = "import std.net; import std.net.dns; import std.net.http.server as http; import std.net.http.client; import std.net.quic;";
    let mut source = String::from(imports);
    for (index, call) in calls.iter().enumerate() {
        use std::fmt::Write as _;
        write!(source, "\nfn probe{index}(conn: net.Connection, server: http.Server, stream: quic.QUICStream) {{ let _ = {call}; }}").unwrap();
    }
    let dir = tempdir();
    let input = dir.path().join("timeouts.hew");
    for (timeout, status) in [("250ms", 0), ("250", 1)] {
        std::fs::write(&input, source.replace("TIME", timeout)).unwrap();
        let mut command = Command::new(hew_binary());
        command.arg("check").arg(&input).env("NO_COLOR", "1");
        let output = run_bounded_command(command, "check network timeout units");
        assert_eq!(
            output.status.code(),
            Some(status),
            "{}",
            describe_output(&output)
        );
        if status == 1 {
            let diagnostics = String::from_utf8_lossy(&output.stderr);
            for (index, call) in calls.iter().enumerate() {
                let location = format!("timeouts.hew:{}:", index + 2);
                assert!(
                    diagnostics.lines().any(|line| line.contains(&location)
                        && line.contains("error[")
                        && line.contains("duration")),
                    "{call}: {diagnostics}"
                );
            }
        }
    }
}

#[test]
fn dns_resolution_returns_typed_results_and_timed_errors() {
    run_tcp(
        r#"
import std.net;
import std.net.dns;

fn main() {
    match dns.resolve("127.0.0.1", timeout: 0ns) {
        .Err(net.NetError.TimedOut(_)) => {}
        _ => panic("zero must refuse resolution"),
    }
    match dns.lookup_host("127.0.0.1", timeout: -1s) {
        .Err(net.NetError.TimedOut(_)) => {}
        _ => panic("negative must refuse resolution"),
    }
    let direct = dns.lookup_host("127.0.0.1").expect("numeric host");
    println(direct);
    let timed = dns.lookup_host("127.0.0.1", timeout: 1s).expect("timed numeric host");
    println(timed);
    let addrs = dns.resolve("127.0.0.1", timeout: 1s).expect("timed resolve");
    println(addrs.len() > 0);
    match dns.resolve("") {
        .Err(net.NetError.InvalidArgument(detail)) => println(!detail.is_empty()),
        _ => panic("expected InvalidArgument for empty hostname"),
    }
    match dns.lookup_host("", timeout: 1s) {
        .Err(net.NetError.InvalidArgument(detail)) => println(!detail.is_empty()),
        _ => panic("expected InvalidArgument for timed empty hostname"),
    }
    match dns.resolve("127.0.0.1\0suffix") {
        .Err(net.NetError.InvalidArgument(detail)) => println(detail.contains("NUL")),
        _ => panic("expected InvalidArgument for embedded NUL"),
    }
    match dns.resolve("this-host-does-not-exist.invalid.test") {
        .Err(net.NetError.AddressNotAvailable(_)) => println("not-found"),
        .Err(net.NetError.Message(_)) => println("not-found"),
        _ => panic("expected DNS error for unresolvable host"),
    }
}
"#,
        "127.0.0.1\n127.0.0.1\ntrue\ntrue\ntrue\ntrue\nnot-found\n",
    );
}
