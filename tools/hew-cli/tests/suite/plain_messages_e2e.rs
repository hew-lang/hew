//! End-to-end tests for plain composite managed-child analysis, untimed
//! one-way sends without `RequestState`, and void one-way handlers skipping
//! reply setup (O0 and O2).

use crate::support;

use std::process::Command;
use support::{describe_output, hew_binary, require_codegen, run_bounded_command, tempdir};

fn run_both_opts_expect_status(name: &str, source: &str, expect_success: bool) -> (String, String) {
    require_codegen();
    let directory = tempdir();
    let input = directory.path().join(format!("{name}.hew"));
    std::fs::write(&input, source).unwrap();
    let mut first = None;
    for opt in ["0", "2"] {
        let binary =
            hew_testutil::compiled_binary_path(directory.path(), &format!("{name}-o{opt}"));
        let mut build = Command::new(hew_binary());
        build
            .args(["build", crate::support::LINK])
            .arg(&input)
            .args(["--opt-level", opt, "-o"])
            .arg(&binary);
        let output = run_bounded_command(build, format!("build {name} O{opt}"));
        assert!(output.status.success(), "{}", describe_output(&output));

        let mut run = Command::new(&binary);
        run.env("HEW_WORKERS", "1").env("HEW_SPIN", "0");
        let output = run_bounded_command(run, format!("run {name} O{opt}"));
        assert_eq!(
            output.status.success(),
            expect_success,
            "{}",
            describe_output(&output)
        );
        if expect_success {
            assert!(output.stderr.is_empty(), "{}", describe_output(&output));
        }
        let stdout = String::from_utf8_lossy(&output.stdout).into_owned();
        let stderr = String::from_utf8_lossy(&output.stderr).into_owned();
        if let Some((expected_out, _)) = &first {
            assert_eq!(&stdout, expected_out, "{name} diverged at O{opt}");
        } else {
            first = Some((stdout, stderr));
        }
    }
    first.unwrap()
}

fn run_both_opts(name: &str, source: &str) -> String {
    run_both_opts_expect_status(name, source, true).0
}

#[test]
fn max_heap_enforces_limits_with_nested_plain_structs_and_string_enum_variants() {
    let source = r#"type Inner {
    a: i64;
    b: i64;
}

type Outer {
    inner: Inner;
    tag: i64;
}

enum Packet {
    Empty;
    Plain(Outer);
    Text(string);
}

#[max_heap(128)]
actor PlainCollector {
    var items: Vec<Outer>;

    receive fn push(o: Outer) -> i64 {
        items.push(o);
        items.len()
    }
}

#[max_heap(128)]
actor PacketReceiver {
    var last: string;

    receive fn handle(p: Packet) -> i64 {
        match p {
            .Empty => 0,
            .Plain(o) => o.inner.a + o.inner.b + o.tag,
            .Text(s) => {
                let n = s.len();
                last = s;
                n
            }
        }
    }
}

fn main() {
    let c = spawn PlainCollector { items: Vec.new() };
    var accepted: i64 = 0;
    var trapped: i64 = 0;
    var i: i64 = 0;
    while i < 16 {
        let msg = Outer { inner: Inner { a: i, b: i + 1 }, tag: 3 };
        match c.push(msg) {
            .Ok(_) => {
                accepted += 1;
            }
            .Err(_) => {
                trapped += 1;
                break;
            }
        }
        i += 1;
    }
    stop(c);
    stopped(c);

    let r = spawn PacketReceiver { last: "" };
    let r_empty = r.handle(Packet.Empty).expect("empty");
    let r_plain = r.handle(Packet.Plain(Outer {
        inner: Inner { a: 4, b: 5 },
        tag: 6,
    })).expect("plain");
    let r_small = r.handle(Packet.Text("hello")).expect("small text");
    // A 200-byte string exceeds #[max_heap(128)] and must still be caught
    // because the enum variant with `string` keeps `has_managed_children = true`.
    var big = "0123456789";
    var k: i64 = 0;
    while k < 5 {
        big = big + big;
        k += 1;
    }
    let big_refused = match r.handle(Packet.Text(big)) {
        .Ok(_) => 0,
        .Err(_) => 1,
    };
    stop(r);
    stopped(r);

    println(f"plain_ok={accepted > 0} plain_trapped={trapped} e={r_empty} p={r_plain} s={r_small} big_refused={big_refused}");
}
"#;
    let (out, err) = run_both_opts_expect_status("max_heap_plain_and_enum", source, false);
    assert_eq!(
        out,
        "plain_ok=true plain_trapped=1 e=0 p=15 s=5 big_refused=1\n"
    );
    assert!(
        err.contains("HeapExceeded")
            && err.contains("PlainCollector")
            && err.contains("PacketReceiver"),
        "expected HeapExceeded crash reports for both actors: {err}"
    );
}

#[test]
fn actor_message_with_stream_inside_transfers_cleanly() {
    let source = r#"import std.stream;

type StreamCarrier {
    id: i64;
    input: stream.Stream<i64>;
}

actor Consumer {
    var total: i64;

    receive fn drain(carrier: StreamCarrier) -> i64 {
        var sum: i64 = carrier.id;
        loop {
            match carrier.input.recv() {
                .Some(v) => {
                    sum += v;
                }
                .None => break,
            }
        }
        total += sum;
        sum
    }
}

fn main() {
    let (tx, rx): (stream.Sink<i64>, stream.Stream<i64>) = stream.pipe(4).expect("pipe");
    tx.send(10).expect("s1");
    tx.send(20).expect("s2");
    tx.send(30).expect("s3");
    tx.close();

    let consumer = spawn Consumer { total: 0 };
    let got = consumer.drain(StreamCarrier { id: 7, input: rx }).expect("drain");
    println(f"sum={got}");
    stop(consumer);
    stopped(consumer);
}
"#;
    let out = run_both_opts("stream_in_actor_message", source);
    assert_eq!(out, "sum=67\n");
}

#[test]
fn one_way_void_sends_handle_overflow_drops_and_stopped_actor() {
    let source = r#"import std.stream;

actor GateReceiver {
    mailbox {
        capacity: 2;
        overflow: fail;
    }
    var received: i64;

    receive fn block_until(gate: stream.Stream<i64>) {
        let _ = gate.recv();
    }

    receive fn ping(v: i64) {
        received += v;
    }

    receive fn total() -> i64 {
        received
    }
}

fn main() {
    let (tx, rx): (stream.Sink<i64>, stream.Stream<i64>) = stream.pipe(0).expect("gate");
    let recv = spawn GateReceiver { received: 0 };

    // Hold the actor inside `block_until` so untimed one-way sends queue up
    // without allocating a RequestState and overflow rejects cleanly.
    let _ = mailbox(recv).block_until(rx).expect("block");

    var accepted: i64 = 0;
    var rejected: i64 = 0;
    var i: i64 = 1;
    while i <= 6 {
        match mailbox(recv, on_full: .Reject).ping(i) {
            .Ok(_) => {
                accepted += 1;
            }
            .Err(_) => {
                rejected += 1;
            }
        }
        i += 1;
    }

    tx.send(1).expect("release");
    tx.close();

    let got_total = recv.total().expect("total");

    // Stopping the actor causes subsequent one-way sends to return Err cleanly.
    stop(recv);
    stopped(recv);
    let after_stop_err = match mailbox(recv).ping(99) {
        .Ok(_) => 0,
        .Err(_) => 1,
    };

    println(f"accepted={accepted >= 1} rejected={rejected >= 1} total={got_total > 0} stopped_err={after_stop_err}");
}
"#;
    let out = run_both_opts("one_way_drops_and_stopped", source);
    assert_eq!(
        out,
        "accepted=true rejected=true total=true stopped_err=1\n"
    );
}

#[test]
fn cancelled_blocked_one_way_send_unwinds_cleanly() {
    let source = r#"import std.stream;

actor BlockingSink {
    mailbox {
        capacity: 1;
        waiters: 4;
        overflow: block;
    }
    var count: i64;

    receive fn hold(gate: stream.Stream<i64>) {
        let _ = gate.recv();
    }

    receive fn bump(x: i64) {
        count += x;
    }

    receive fn read() -> i64 {
        count
    }
}

fn main() {
    let (tx, rx): (stream.Sink<i64>, stream.Stream<i64>) = stream.pipe(0).expect("gate");
    let sink = spawn BlockingSink { count: 0 };
    let _ = mailbox(sink).hold(rx).expect("hold");
    // Fill the single queued slot so the next blocking send parks.
    let _ = mailbox(sink).bump(1).expect("fill");
    var recovered: i64 = 0;
    scope {
        let _parked = fork {
            let _ = mailbox(sink).bump(2);
            0
        };
        let _canceller = fork {
            panic("cancel blocked send");
            0
        };
    } handle failure {
        recovered = 1;
    };
    tx.send(1).expect("unblock");
    tx.close();
    let got = sink.read().expect("read");
    stop(sink);
    stopped(sink);
    println(f"recovered={recovered} count={got}");
}
"#;
    let out = run_both_opts("cancelled_blocked_send", source);
    assert_eq!(out, "recovered=1 count=1\n");
}

/// A fixed array looks plain but owns storage of its own, which has to be
/// charged to the actor that receives it.
#[test]
fn arrays_in_messages_are_charged_to_the_receiver() {
    let source = r#"type Cell {
    grid: [i64; 64];
}

#[max_heap(1500)]
actor Roomy {
    var last: Option<Cell>;

    receive fn sum(xs: [i64; 3]) -> i64 {
        xs[0] + xs[1] + xs[2]
    }

    receive fn swap(c: Cell) -> Option<Cell> {
        let old = last;
        last = .Some(c);
        old
    }
}

fn main() {
    let roomy = spawn Roomy { last: .None };
    let sum = roomy.sum([1, 2, 3]).expect("sum");
    println(f"sum {sum}");
    for i in 0..20 {
        match roomy.swap(Cell { grid: [i; 64] }).expect("swap") {
            .Some(cell) => assert(cell.grid[63] == i - 1),
            .None => println("first"),
        }
    }
}
"#;
    assert_eq!(run_both_opts("message_arrays", source), "sum 6\nfirst\n");

    let source = r#"type Cell {
    grid: [i64; 64];
}

#[max_heap(96)]
actor Small {
    var last: Option<Cell>;

    receive fn keep(c: Cell) -> i64 {
        last = .Some(c);
        1
    }
}

fn main() {
    let small = spawn Small { last: .None };
    match small.keep(Cell { grid: [7; 64] }) {
        .Ok(_) => println("kept"),
        .Err(_) => println("refused"),
    }
}
"#;
    let (stdout, stderr) = run_both_opts_expect_status("message_array_over_limit", source, false);
    assert_eq!(stdout, "refused\n");
    assert!(stderr.contains("HeapExceeded"), "{stderr}");
}
