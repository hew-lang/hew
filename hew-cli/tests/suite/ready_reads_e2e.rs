//! End-to-end tests for ready generator stream reads (including `lines()`,
//! nested generators, partial drop closing held resources, cancellation while
//! parked after a ready read, and generator reads from direct actor handlers
//! under request deadline, `stop`/`terminate`, and `#[max_heap]`), at O0 and
//! O2 across native threads and WASI.

use crate::support;

use std::fmt::Write as _;
use std::fs;
use std::process::Command;

use support::{
    describe_output, hew_binary, repo_root, require_codegen, require_wasi_runner,
    run_bounded_command,
};

fn run_native_and_wasi(
    name: &str,
    source: &str,
    args: &[&str],
    run_wasi: bool,
    expect_success: bool,
) -> (String, String) {
    require_codegen();
    let dir = support::tempdir();
    let path = dir.path().join(format!("{name}.hew"));
    fs::write(&path, source).expect("write fixture");
    let mut expected: Option<(String, String)> = None;

    for opt in ["0", "2"] {
        let binary =
            hew_testutil::compiled_binary_path(dir.path(), &format!("{name}-native-o{opt}"));
        let mut build = Command::new(hew_binary());
        build
            .args(["build", crate::support::LINK, "--opt-level", opt, "-o"])
            .arg(&binary)
            .arg(&path)
            .current_dir(repo_root());
        let build_out = run_bounded_command(build, format!("build {name} native O{opt}"));
        assert!(
            build_out.status.success(),
            "build {name} native O{opt} failed\n{}",
            describe_output(&build_out)
        );

        let mut cmd = Command::new(&binary);
        cmd.args(args)
            .env("HEW_WORKERS", "2")
            .env("HEW_SPIN", "0")
            .current_dir(repo_root());
        let output = run_bounded_command(cmd, format!("run {name} native O{opt}"));
        assert_eq!(
            output.status.success(),
            expect_success,
            "run {name} native O{opt} unexpected exit\n{}",
            describe_output(&output)
        );
        let stdout = String::from_utf8_lossy(&output.stdout).into_owned();
        let stderr = String::from_utf8_lossy(&output.stderr).into_owned();
        if let Some((prev_out, _)) = &expected {
            assert_eq!(&stdout, prev_out, "{name} diverged at native O{opt}");
        } else {
            expected = Some((stdout, stderr));
        }
    }

    if run_wasi {
        require_wasi_runner();
        for opt in ["0", "2"] {
            let mut cmd = Command::new(hew_binary());
            cmd.args(["run", "--target", "wasm32-wasi", "--opt-level", opt])
                .arg(&path)
                .current_dir(repo_root());
            let output = run_bounded_command(cmd, format!("run {name} wasi O{opt}"));
            assert_eq!(
                output.status.success(),
                expect_success,
                "run {name} wasi O{opt} unexpected exit\n{}",
                describe_output(&output)
            );
            let stdout = String::from_utf8_lossy(&output.stdout).into_owned();
            assert_eq!(
                &stdout,
                &expected.as_ref().unwrap().0,
                "{name} diverged at WASI O{opt}"
            );
        }
    }

    expected.unwrap()
}

#[test]
fn file_lines_ready_reads_o0_and_o2() {
    let dir = support::tempdir();
    let data = dir.path().join("sample.txt");
    let mut body = String::new();
    for i in 0..200 {
        let _ = writeln!(body, "line-{i},value-{}", i * 3);
    }
    fs::write(&data, &body).expect("write sample file");

    let source = r#"
import std.fs;
import std.os;
import std.stream;

fn main() fails fs.IoError {
    let args = os.args_tail();
    let raw = stream.open(args[0])?;
    let lines = raw.lines();
    var count = 0;
    var first = "";
    var last = "";
    for item in lines {
        let line = item?;
        if count == 0 {
            first = line;
        }
        last = line;
        count += 1;
    }
    println(f"count={count} first={first} last={last}");
}
"#;
    let path_str = data.to_str().expect("utf-8 temp path");
    let (out, _) = run_native_and_wasi("file_lines_ready", source, &[path_str], false, true);
    assert_eq!(
        out,
        "count=200 first=line-0,value-0 last=line-199,value-597\n"
    );
}

#[test]
fn generator_ready_pending_and_select_reads_native_and_wasi() {
    let source = r#"
import std.stream;

gen fn numbers(limit: i64) -> i64 {
    var i = 0;
    while i < limit {
        yield i;
        i += 1;
    }
}

gen fn relay(consume input: stream.Stream<i64>) -> i64 {
    for x in input {
        yield x * 10;
    }
}

fn main() {
    let g = stream.from_generator(numbers(5));
    var ready_sum = 0;
    for v in g {
        ready_sum += v;
    }

    let (tx, rx): (stream.Sink<i64>, stream.Stream<i64>) = stream.pipe(2).expect("pipe");
    let relayed = stream.from_generator(relay(rx));
    let producer = fork {
        sleep(5ms);
        tx.send(1).expect("send 1");
        sleep(5ms);
        tx.send(2).expect("send 2");
        tx.send(3).expect("send 3");
        tx.finish();
    };
    var relayed_sum = 0;
    for v in relayed {
        relayed_sum += v;
    }
    await producer;

    let (_empty_tx, empty_rx): (stream.Sink<i64>, stream.Stream<i64>) = stream.pipe(1).expect("pipe");
    let selected_gen = stream.from_generator(numbers(3));
    var selected_first = -1;
    select {
        _x from empty_rx.recv() => {
            selected_first = -2;
        }
        v from selected_gen.recv() => {
            selected_first = v ?? -3;
        }
        after 1s => {
            selected_first = -4;
        }
    };
    var rest_sum = 0;
    for v in selected_gen {
        rest_sum += v;
    }

    println(f"ready={ready_sum} relayed={relayed_sum} first={selected_first} rest={rest_sum}");
}
"#;
    let (out, _) = run_native_and_wasi("gen_ready_pending", source, &[], true, true);
    assert_eq!(out, "ready=10 relayed=60 first=0 rest=3\n");
}

#[test]
fn generator_nested_and_partial_drop_closes_value_native_and_wasi() {
    let source = r#"
import std.stream;

#[resource]
type Guard {
    tag: string;
}

impl Guard {
    fn close(consume self) {
        println(f"closed:{self.tag}");
    }
}

gen fn inner_gen(n: i64) -> i64 {
    var i = 1;
    while i <= n {
        yield i;
        i += 1;
    }
}

gen fn outer_gen(consume upstream: stream.Stream<i64>) -> i64 {
    for v in upstream {
        yield v * v;
    }
}

gen fn guarded_gen(label: string) -> i64 {
    let _g = Guard { tag: label };
    yield 10;
    yield 20;
    yield 30;
}

fn take_one_then_drop() -> i64 {
    let s = stream.from_generator(guarded_gen("halfway"));
    let first = s.recv() ?? -1;
    first
}

fn main() {
    // 1. Generator reading another generator (both ready).
    let nested = stream.from_generator(outer_gen(stream.from_generator(inner_gen(4))));
    var nested_sum = 0;
    for v in nested {
        nested_sum += v;
    }
    println(f"nested={nested_sum}");

    // 2. Generator dropped half-way closes its held resource.
    let first = take_one_then_drop();
    println(f"first={first}");
}
"#;
    let (out, _) = run_native_and_wasi("gen_nested_drop", source, &[], true, true);
    assert_eq!(out, "nested=30\nclosed:halfway\nfirst=10\n");
}

#[test]
fn generator_cancelled_while_parked_after_ready_read_native_and_wasi() {
    let source = r#"
import std.stream;

#[resource]
type Guard {
    tag: string;
}

impl Guard {
    fn close(consume self) {
        println(f"closed:{self.tag}");
    }
}

gen fn ready_then_park(consume input: stream.Stream<i64>) -> i64 {
    let _g = Guard { tag: "parked_gen" };
    yield 7;
    for v in input {
        yield v;
    }
}

fn main() {
    let (_tx, rx): (stream.Sink<i64>, stream.Stream<i64>) = stream.pipe(1).expect("pipe");
    let g = stream.from_generator(ready_then_park(rx));
    let (read_tx, read): (stream.Sink<i64>, stream.Stream<i64>) = stream.pipe(1).expect("pipe");

    scope {
        let reader = fork {
            let first = g.recv() ?? -1;
            println(f"first={first}");
            let _ = read_tx.send(first);
            let _second = g.recv();
            println("unexpected_second");
        };
        let canceller = fork {
            let _ = read.recv();
            panic("cancel_parked_reader");
        };
        let _ = await reader;
        let _ = await canceller;
    } handle _ {
        println("cancelled_cleanly");
    };
}
"#;
    let (out, _) = run_native_and_wasi("gen_cancel_after_ready", source, &[], true, true);
    assert!(out.contains("first=7\n"), "{out}");
    assert!(out.contains("closed:parked_gen\n"), "{out}");
    assert!(out.contains("cancelled_cleanly\n"), "{out}");
    assert!(!out.contains("unexpected_second"), "{out}");
}

#[test]
#[allow(
    clippy::too_many_lines,
    reason = "embedded Hew fixture tests deadline, stop and heap limit on direct handlers together"
)]
fn generator_in_direct_actor_handler_deadline_stop_and_heap_limit_native_and_wasi() {
    let source = r#"
import std.stream;

#[resource]
type Guard {
    tag: string;
}

impl Guard {
    fn close(consume self) {
        println(f"closed:{self.tag}");
    }
}

actor SlowDownstream {
    receive fn slow() -> i64 {
        sleep(5s);
        99
    }
}

gen fn ask_downstream(w: SlowDownstream) -> i64 {
    yield 1;
    match w.slow() {
        .Ok(v) => yield v,
        .Err(_) => yield -42,
    }
}

gen fn small_strings() -> string {
    yield "ab";
    yield "cde";
}

gen fn big_strings() -> string {
    yield "x".repeat(512);
}

gen fn ready_then_sleep(tag: string, consume started: stream.Sink<i64>) -> i64 {
    let _g = Guard { tag: tag };
    yield 1;
    let _ = started.send(1);
    sleep(5s);
    yield 2;
}

fn sum_lengths(consume s: stream.Stream<string>) -> i64 {
    var total = 0;
    for item in s {
        total += item.len();
    }
    total
}

fn drain_ints(consume s: stream.Stream<i64>) -> i64 {
    var total = 0;
    for item in s {
        total += item;
    }
    total
}

// None of these handlers reads the stream itself: each hands it to a helper.
actor DirectGenActor {
    receive fn pull_deadline(w: SlowDownstream) -> i64 {
        let sum = drain_ints(stream.from_generator(ask_downstream(w)));
        println(f"deadline_sum={sum}");
        sum
    }

    receive fn pull_slow(tag: string, consume started: stream.Sink<i64>) {
        let _ = drain_ints(stream.from_generator(ready_then_sleep(tag, started)));
    }

    receive fn ping() -> i64 {
        7
    }
}

#[max_heap(256)]
actor DirectBoundedGenActor {
    receive fn pull_small() -> i64 {
        sum_lengths(stream.from_generator(small_strings()))
    }

    receive fn pull_big() -> i64 {
        sum_lengths(stream.from_generator(big_strings()))
    }
}

fn main() {
    // 1. Request deadline on a direct handler reading a generator: the
    //    generator's downstream ask inherits the 500ms deadline and finishes
    //    early with -42 (sum = 1 + -42 = -41), leaving the actor responsive.
    let slow = spawn SlowDownstream;
    let a = spawn DirectGenActor;
    var expired = false;
    scope within 500ms {
        let _ = a.pull_deadline(slow);
    } handle _ {
        expired = true;
    };
    // The answer comes after the handler has printed its sum.
    assert(a.ping().expect("actor responsive after deadline") == 7);
    println(f"deadline_expired={expired}");
    stop(a);
    stopped(a);
    terminate(slow);
    stopped(slow);

    // 2. Terminate (cancellation) on a direct handler reading a generator.
    let b = spawn DirectGenActor;
    let (started_tx, started): (stream.Sink<i64>, stream.Stream<i64>) =
        stream.pipe(1).expect("pipe");
    let _ = mailbox(b).pull_slow("stop_gen", started_tx).expect("queued");
    assert(started.recv() == .Some(1));
    terminate(b);
    stopped(b);
    println("terminated_ok");

    // 3. #[max_heap] on a direct handler reading small vs oversized generators.
    let c = spawn DirectBoundedGenActor;
    assert(c.pull_small().expect("small within budget") == 5);
    println("small_ok");
    match c.pull_big() {
        .Err(_) => println("heap_limit_refused"),
        .Ok(_) => panic("expected heap limit refusal"),
    }
    stopped(c);
    println("all_direct_ok");
}
"#;
    let (out, stderr) = run_native_and_wasi("gen_direct_actor", source, &[], true, false);
    assert!(out.contains("deadline_expired=true\n"), "{out}");
    assert!(out.contains("deadline_sum=-41\n"), "{out}");
    assert!(out.contains("closed:stop_gen\n"), "{out}");
    assert!(out.contains("terminated_ok\n"), "{out}");
    assert!(out.contains("small_ok\n"), "{out}");
    assert!(out.contains("heap_limit_refused\n"), "{out}");
    assert!(out.ends_with("all_direct_ok\n"), "{out}");
    assert!(stderr.contains("HeapExceeded"), "{stderr}");
}

/// A helper that borrows the stream, and a handler that reads one from a
/// field, have no frame of their own to resume. The generator asks an actor,
/// which asks the reader back once the reader is free again.
#[test]
fn generator_read_by_borrow_and_from_an_actor_field_native_and_wasi() {
    let source = r#"
import std.stream;

actor Echo {
    receive fn double(n: i64) -> i64 {
        n * 2
    }
    receive fn back(reader: Reader) -> i64 {
        reader.probe().expect("the reader is free")
    }
}

gen fn doubled(echo: Echo, limit: i64) -> i64 {
    for n in 0..limit {
        yield n;
        yield echo.double(n).expect("echo");
    }
}

fn next(items: stream.Stream<i64>) -> i64 {
    items.recv() ?? -1
}

actor Reader {
    let items: stream.Stream<i64>;

    receive fn borrowed(echo: Echo) -> i64 {
        let local = stream.from_generator(doubled(echo, 50));
        var total = 0;
        for _ in 0..100 {
            total += next(local);
        }
        assert(next(local) == -1);
        total
    }
    receive fn field() -> i64 {
        self.items.recv() ?? -1
    }
    receive fn probe() -> i64 {
        5
    }
}

fn main() {
    let echo = spawn Echo;
    let reader = spawn Reader { items: stream.from_generator(doubled(echo, 50)) };
    println(f"borrowed={reader.borrowed(echo).expect("borrowed")}");
    var total = 0;
    for _ in 0..100 {
        total += reader.field().expect("field");
        assert(echo.back(reader).expect("no wait cycle") == 5);
    }
    println(f"field={total} end={reader.field().expect("end")}");
}
"#;
    let (out, _) = run_native_and_wasi("gen_borrowed_reads", source, &[], true, true);
    assert_eq!(out, "borrowed=3675\nfield=3675 end=-1\n");
}

/// Typed pipes complete ready reads and writes without allocating wait
/// operations, survive backpressure into `SharedSender` and cloned sinks,
/// keep `#[max_heap]` accounting exact across repeated transfers, and keep
/// stackful borrowed/actor-field callers cycle-free (PR 4800 invariant).
#[test]
#[expect(
    clippy::too_many_lines,
    reason = "end-to-end Hew fixture covering backpressure, cloned sinks, max_heap, and stackful reads"
)]
fn typed_pipe_ready_send_recv_backpressure_shared_and_budget_native_and_wasi() {
    let source = r#"
import std.stream;
import std.string;

type Item {
    id: i64;
    label: string;
}

actor Echo {
    receive fn back(reader: PipeReader) -> i64 {
        reader.probe().expect("reader free")
    }
}

fn pull_one(items: stream.Stream<i64>) -> i64 {
    items.recv() ?? -1
}

actor PipeReader {
    let rx: stream.Stream<i64>;

    receive fn field_next() -> i64 {
        self.rx.recv() ?? -1
    }

    receive fn borrowed_sum() -> i64 {
        let (ltx, lrx): (stream.Sink<i64>, stream.Stream<i64>) = stream.pipe(4).expect("pipe");
        let p = fork {
            for i in 0..20 {
                ltx.send(i).expect("send");
            }
            ltx.finish();
        };
        var total = 0;
        for _ in 0..20 {
            total += pull_one(lrx);
        }
        assert(pull_one(lrx) == -1);
        await p;
        total
    }

    receive fn probe() -> i64 {
        9
    }
}

#[max_heap(64)]
actor BoundedPipeActor {
    receive fn small_roundtrip(rounds: i64) -> i64 {
        let (tx, rx): (stream.Sink<i64>, stream.Stream<i64>) = stream.pipe(2).expect("pipe");
        var total = 0;
        // More total slot bytes than the 64-byte cap: proves exact refund on every read.
        for i in 0..rounds {
            tx.send(i).expect("small send");
            total += rx.recv().expect("small recv");
        }
        tx.finish();
        assert(rx.recv() == .None);
        total
    }

    receive fn overflow_queue() -> i64 {
        let (tx, rx): (stream.Sink<i64>, stream.Stream<i64>) = stream.pipe(16).expect("pipe");
        // Each queued i64 reserves 8 slot bytes; 12 queued items exceed the 64-byte cap.
        for i in 0..12 {
            tx.send(i).expect("overflow send");
        }
        let _ = rx.recv();
        1
    }
}

fn main() {
    // 1. Backpressure + string + struct typed pipes (capacity 2 forces SharedSender).
    let (s_tx, s_rx): (stream.Sink<string>, stream.Stream<string>) = stream.pipe(2).expect("pipe");
    let (i_tx, i_rx): (stream.Sink<Item>, stream.Stream<Item>) = stream.pipe(2).expect("pipe");
    let t1 = fork {
        for i in 0..60 {
            s_tx.send(f"v{i}").expect("send str");
        }
        s_tx.finish();
    };
    let t2 = fork {
        var idx = 0;
        for s in s_rx {
            i_tx.send(Item { id: idx, label: s }).expect("send item");
            idx += 1;
        }
        i_tx.finish();
    };
    var item_sum = 0;
    var label_bytes = 0;
    for it in i_rx {
        item_sum += it.id;
        label_bytes += it.label.len();
    }
    await t1;
    await t2;

    // 2. Cloned Sink<i64> shared by two concurrent producers.
    let (c_tx1, c_rx): (stream.Sink<i64>, stream.Stream<i64>) = stream.pipe(4).expect("pipe");
    let c_tx2 = c_tx1.clone();
    let p1 = fork {
        for i in 1..51 {
            c_tx1.send(i).expect("p1");
        }
        c_tx1.finish();
    };
    let p2 = fork {
        for i in 51..101 {
            c_tx2.send(i).expect("p2");
        }
        c_tx2.finish();
    };
    var shared_sum = 0;
    for v in c_rx {
        shared_sum += v;
    }
    await p1;
    await p2;

    // 3. Exact #[max_heap] reservation/refund (80 rounds * 8B > 256B cap) and refusal.
    let bounded = spawn BoundedPipeActor;
    let bounded_sum = bounded.small_roundtrip(80).expect("within budget");
    let refused = match bounded.overflow_queue() {
        .Err(_) => true,
        .Ok(_) => false,
    };
    stopped(bounded);

    // 4. Stackful borrowed and actor-field reads stay cycle-free.
    let echo = spawn Echo;
    let (f_tx, f_rx): (stream.Sink<i64>, stream.Stream<i64>) = stream.pipe(4).expect("pipe");
    let reader = spawn PipeReader { rx: f_rx };
    let borrowed = reader.borrowed_sum().expect("borrowed");
    let feeder = fork {
        for i in 0..10 {
            f_tx.send(i).expect("feed");
        }
        f_tx.finish();
    };
    var field_sum = 0;
    for _ in 0..10 {
        field_sum += reader.field_next().expect("field");
        assert(echo.back(reader).expect("no wait cycle") == 9);
    }
    assert(reader.field_next().expect("eof") == -1);
    await feeder;

    println(f"items={item_sum} bytes={label_bytes} shared={shared_sum} bounded={bounded_sum} refused={refused} borrowed={borrowed} field={field_sum}");
}
"#;
    let (out, stderr) = run_native_and_wasi("typed_pipe_ready", source, &[], true, false);
    assert_eq!(
        out,
        "items=1770 bytes=170 shared=5050 bounded=3160 refused=true borrowed=190 field=45\n"
    );
    assert!(stderr.contains("HeapExceeded"), "{stderr}");
}
