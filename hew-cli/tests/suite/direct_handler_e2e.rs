//! End-to-end coverage of direct (non-resumable) actor handlers across
//! native O0/O2 and WASI O0/O2, covering both asked and one-way deliveries.

use crate::support;

use std::process::Command;
use support::{
    describe_output, hew_binary, require_codegen, require_wasi_runner, run_bounded_command, tempdir,
};

fn run_native_and_wasi(
    name: &str,
    source: &str,
    extra_env: &[(&str, &str)],
    run_wasi: bool,
    expect_success: bool,
    expect_empty_stderr: bool,
) -> (String, String) {
    require_codegen();
    let directory = tempdir();
    let input = directory.path().join(format!("{name}.hew"));
    std::fs::write(&input, source).unwrap();
    let mut expected = None;
    for opt in ["0", "2"] {
        let binary =
            hew_testutil::compiled_binary_path(directory.path(), &format!("{name}-native-o{opt}"));
        let mut build = Command::new(hew_binary());
        build
            .args(["build", crate::support::LINK])
            .arg(&input)
            .args(["--opt-level", opt, "-o"])
            .arg(&binary);
        let output = run_bounded_command(build, format!("build {name} native O{opt}"));
        assert!(output.status.success(), "{}", describe_output(&output));

        let mut run = Command::new(&binary);
        run.env("HEW_WORKERS", "2").env("HEW_SPIN", "0");
        for (k, v) in extra_env {
            run.env(k, v);
        }
        let output = run_bounded_command(run, format!("run {name} native O{opt}"));
        assert_eq!(
            output.status.success(),
            expect_success,
            "{}",
            describe_output(&output)
        );
        if expect_empty_stderr {
            assert!(output.stderr.is_empty(), "{}", describe_output(&output));
        }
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
            let mut run = Command::new(hew_binary());
            run.arg("run")
                .arg(&input)
                .args(["--target", "wasm32-wasi", "--opt-level", opt]);
            let output = run_bounded_command(run, format!("run {name} wasi O{opt}"));
            assert_eq!(
                output.status.success(),
                expect_success,
                "{}",
                describe_output(&output)
            );
            if expect_empty_stderr {
                assert!(output.stderr.is_empty(), "{}", describe_output(&output));
            }
            let stdout = String::from_utf8_lossy(&output.stdout).into_owned();
            assert_eq!(
                &stdout,
                &expected.as_ref().unwrap().0,
                "{name} diverged on WASI O{opt}"
            );
        }
    }
    expected.unwrap()
}

#[test]
fn direct_handler_returns_defer_close_clone_and_release_order() {
    let source = r#"#[resource]
type Tag {
    label: string;
}

impl Clone for Tag {
    fn clone(self) -> Tag {
        println(f"clone:{self.label}");
        Tag { label: f"{self.label}_copy" }
    }
}

impl Tag {
    fn close(consume self) {
        println(f"close:{self.label}");
    }
}

actor BoxActor {
    var held: Tag;

    receive fn echo_asked(arg: Tag) -> Tag {
        defer println("defer:asked");
        let reply = arg.clone();
        println(f"body:asked:{held.label}");
        reply
    }

    receive fn echo_oneway(arg: Tag) {
        defer println("defer:oneway");
        let reply = arg.clone();
        println(f"body:oneway:{held.label}:{reply.label}");
    }

    receive fn ping() -> i64 {
        42
    }
}

fn main() {
    let a = spawn BoxActor { held: Tag { label: "state" } };
    {
        let r = a.echo_asked(Tag { label: "arg1" }).expect("asked");
        println(f"got:{r.label}");
    };
    let _ = mailbox(a).echo_oneway(Tag { label: "arg2" }).expect("oneway");
    assert(a.ping().expect("drain") == 42);
    stop(a);
    stopped(a);
    println("done");
}
"#;
    let (out, _) = run_native_and_wasi(
        "direct_returns_defer_close_clone",
        source,
        &[],
        true,
        true,
        true,
    );
    let lines: Vec<&str> = out.lines().collect();
    assert!(lines.contains(&"clone:arg1"), "{out}");
    assert!(lines.contains(&"body:asked:state"), "{out}");
    assert!(lines.contains(&"defer:asked"), "{out}");
    assert!(lines.contains(&"got:arg1_copy"), "{out}");
    assert!(lines.contains(&"clone:arg2"), "{out}");
    assert!(lines.contains(&"body:oneway:state:arg2_copy"), "{out}");
    assert!(lines.contains(&"defer:oneway"), "{out}");
    let close_arg1 = lines.iter().position(|l| *l == "close:arg1").unwrap();
    let close_arg2 = lines.iter().position(|l| *l == "close:arg2").unwrap();
    let close_arg2_copy = lines.iter().position(|l| *l == "close:arg2_copy").unwrap();
    let close_state = lines.iter().position(|l| *l == "close:state").unwrap();
    assert!(
        close_arg1 < close_state && close_arg2 < close_state && close_arg2_copy < close_state,
        "arguments and discarded one-way reply must close before actor state:\n{out}"
    );
    assert_eq!(lines.last().copied(), Some("done"));
}

#[test]
fn direct_handler_panic_stack_overflow_self_stop_and_supervised_restart() {
    let source = r#"fn blow_stack(n: i64) -> i64 {
    let a = n + 1;
    let b = a + 2;
    let c = b + 3;
    let d = c + 4;
    if n < 0 {
        return d;
    }
    blow_stack(n + 1) + d
}

actor Worker {
    var count: i64 = 0;

    receive fn bump() -> i64 {
        count = count + 1;
        count
    }

    receive fn fail_asked() -> i64 {
        defer println("defer:panic_asked");
        panic("boom asked");
        0
    }

    receive fn fail_oneway() {
        defer println("defer:panic_oneway");
        panic("boom oneway");
    }

    receive fn overflow_asked() -> i64 {
        blow_stack(1)
    }

    receive fn stop_self_asked() -> i64 {
        stop(self);
        7
    }

    receive fn stop_self_oneway() {
        stop(self);
    }
}

supervisor Sup {
    strategy: one_for_one;
    intensity: 5 within 10s;
    child worker: Worker;
}

fn main() {
    let sup = spawn Sup;
    assert(sup.worker.bump().expect("first") == 1);
    match sup.worker.fail_asked() {
        .Err(_) => println("asked_panic_caught"),
        .Ok(_) => panic("expected panic"),
    }
    restarted(sup.worker);
    assert(sup.worker.bump().expect("after_asked_restart") == 1);

    // The count tells the restarted worker from the one that crashed. It may
    // be back before this call reaches it.
    assert(sup.worker.bump().expect("second") == 2);
    let _ = mailbox(sup.worker).fail_oneway().expect("queued");
    match sup.worker.bump() {
        .Err(_) => {
            restarted(sup.worker);
            assert(sup.worker.bump().expect("after_oneway_restart") == 1);
        }
        .Ok(count) => assert(count == 1),
    }

    match sup.worker.overflow_asked() {
        .Err(_) => println("overflow_caught"),
        .Ok(_) => panic("expected stack overflow"),
    }
    restarted(sup.worker);
    assert(sup.worker.bump().expect("after_overflow_restart") == 1);

    let a1 = spawn Worker;
    assert(a1.stop_self_asked().expect("self stop reply") == 7);
    stopped(a1);
    println("self_stop_asked_ok");

    let a2 = spawn Worker;
    let _ = mailbox(a2).stop_self_oneway().expect("self stop oneway");
    stopped(a2);
    println("self_stop_oneway_ok");

    stop(sup);
    stopped(sup);
    println("all_ok");
}
"#;
    let (out, stderr) = run_native_and_wasi(
        "direct_panic_overflow_restart",
        source,
        &[],
        true,
        true,
        false,
    );
    assert!(out.contains("defer:panic_asked\n"), "{out}");
    assert!(out.contains("asked_panic_caught\n"), "{out}");
    assert!(out.contains("defer:panic_oneway\n"), "{out}");
    assert!(out.contains("overflow_caught\n"), "{out}");
    assert!(out.contains("self_stop_asked_ok\n"), "{out}");
    assert!(out.contains("self_stop_oneway_ok\n"), "{out}");
    assert!(out.ends_with("all_ok\n"), "{out}");
    assert!(stderr.contains("StackOverflow"), "{stderr}");
}

#[test]
fn direct_handler_max_heap_body_and_reply() {
    let source = r#"#[resource]
type Payload {
    text: string;
}

impl Payload {
    fn close(consume self) {
        println("payload_closed");
    }
}

#[max_heap(128)]
actor SmallBody {
    receive fn exceed_body_asked() -> i64 {
        let s = "x".repeat(512);
        s.len()
    }

    receive fn exceed_body_oneway() {
        let _s = "x".repeat(512);
    }
}

actor BigReplier {
    receive fn make_big() -> Payload {
        Payload { text: "z".repeat(512) }
    }
}

#[max_heap(128)]
actor SmallReceiver {
    receive fn fetch(src: BigReplier) -> i64 {
        match src.make_big() {
            .Ok(p) => p.text.len(),
            .Err(_) => -1,
        }
    }
}

fn main() {
    let b1 = spawn SmallBody;
    match b1.exceed_body_asked() {
        .Err(_) => println("body_asked_refused"),
        .Ok(_) => panic("expected heap exceeded"),
    }
    stopped(b1);

    let b2 = spawn SmallBody;
    let _ = mailbox(b2).exceed_body_oneway().expect("queued");
    stopped(b2);
    println("body_oneway_stopped");

    let replier = spawn BigReplier;
    let recv = spawn SmallReceiver;
    match recv.fetch(replier) {
        .Err(_) => println("receiver_reply_refused"),
        .Ok(n) => println(f"receiver_reply_ok:{n}"),
    }
    stopped(recv);
    stop(replier);
    stopped(replier);
    println("budget_done");
}
"#;
    let (out, stderr) = run_native_and_wasi(
        "direct_max_heap_body_reply",
        source,
        &[],
        true,
        false,
        false,
    );
    assert!(out.contains("body_asked_refused\n"), "{out}");
    assert!(out.contains("body_oneway_stopped\n"), "{out}");
    assert!(out.contains("payload_closed\n"), "{out}");
    assert!(out.contains("receiver_reply_refused\n"), "{out}");
    assert!(out.ends_with("budget_done\n"), "{out}");
    assert!(stderr.contains("HeapExceeded"), "{stderr}");
}

#[test]
fn direct_handler_long_loop_cancel_deadline_and_callee_park() {
    let source = r#"import std.stream;

fn wait_a_little() -> i64 {
    sleep(15ms);
    99
}

fn announce(started: Sink<bool>) {
    started.send(true).expect("announced");
}

actor Looper {
    receive fn spin_forever(started: Sink<bool>) -> i64 {
        defer println("spin_defer");
        announce(started);
        var i: i64 = 0;
        loop {
            i = i + 1;
        }
    }

    receive fn wait_via_callee() -> i64 {
        defer println("callee_defer");
        wait_a_little()
    }

    receive fn wait_oneway() {
        let _ = wait_a_little();
        println("oneway_waited");
    }

    receive fn ping() -> i64 {
        1
    }
}

// Whether the handler began to run before its actor ended.
fn cancel_at_deadline(wait: duration) -> bool {
    let a = spawn Looper;
    let (started, began): (Sink<bool>, Stream<bool>) = stream.pipe(1).expect("pipe");
    scope within wait {
        let _ = a.spin_forever(started);
    } handle failure {
        assert(f"{failure}" == "Deadline");
    };
    terminate(a);
    stopped(a);
    began.recv() ?? false
}

fn main() {
    // 1. Deadline expiry while direct handler runs a long loop, then terminate cancels it.
    //    A deadline can pass before the handler begins, so wait longer until one doesn't.
    var wait = 20ms;
    while !cancel_at_deadline(wait) {
        wait = wait + wait;
    }
    println("deadline_cancelled");

    // 2. Sibling cancellation while direct handler runs a long loop, then terminate cancels it.
    let b = spawn Looper;
    scope {
        let (started, began): (Sink<bool>, Stream<bool>) = stream.pipe(1).expect("pipe");
        let t1 = fork b.spin_forever(started);
        let t2 = fork {
            let _ = began.recv();
            panic("cancel_loop");
        };
        let _ = await t1;
        let _ = await t2;
    } handle failure {
        println("sibling_cancelled");
    };
    terminate(b);
    stopped(b);

    // 3. Direct handler calling an ordinary function that waits (parks fiber).
    let c = spawn Looper;
    assert(c.wait_via_callee().expect("callee wait") == 99);
    let _ = mailbox(c).wait_oneway().expect("queued");
    assert(c.ping().expect("after oneway wait") == 1);
    stop(c);
    stopped(c);
    println("loop_and_park_ok");
}
"#;
    let (out, _) = run_native_and_wasi(
        "direct_loop_cancel_callee_park",
        source,
        &[],
        true,
        true,
        true,
    );
    assert!(out.contains("deadline_cancelled\n"), "{out}");
    assert!(out.contains("sibling_cancelled\n"), "{out}");
    assert!(out.matches("spin_defer\n").count() == 2, "{out}");
    assert!(out.contains("callee_defer\n"), "{out}");
    assert!(out.contains("oneway_waited\n"), "{out}");
    assert!(out.ends_with("loop_and_park_ok\n"), "{out}");
}

#[test]
fn direct_handler_interceptors_metadata_and_tracing() {
    let source = r#"const REQ_ID: MetaKey<i64> = MetaKey.new();

actor Service {
    var seen_sum: i64 = 0;

    #[intercept]
    fn guard(call: Call<Self>) -> Outcome<Self> {
        let incoming = call.trace();
        assert(to_string(incoming.span_id) != "0000000000000000");
        if let .Some(id) = call.meta(REQ_ID) {
            seen_sum = seen_sum + id;
        }
        call.proceed()
    }

    receive fn add_asked(v: i64) -> i64 {
        v + seen_sum
    }

    receive fn add_oneway(v: i64) {
        seen_sum = seen_sum + v;
    }

    receive fn total() -> i64 {
        seen_sum
    }
}

fn main() {
    let svc = spawn Service;
    with (REQ_ID: 10) {
        assert(svc.add_asked(5).expect("asked") == 15);
    }
    with (REQ_ID: 20) {
        let _ = mailbox(svc).add_oneway(3).expect("oneway");
    }
    assert(svc.total().expect("total") == 33);
    stop(svc);
    stopped(svc);
    println("intercept_ok");
}
"#;
    // Run on native O0/O2 and WASI O0/O2 without tracing.
    let (out, _) = run_native_and_wasi("direct_intercept_meta", source, &[], true, true, true);
    assert_eq!(out, "intercept_ok\n");

    // Also run on native O0/O2 with tracing enabled.
    let (traced, _) = run_native_and_wasi(
        "direct_intercept_traced",
        source,
        &[("HEW_TRACE", "1")],
        false,
        true,
        false,
    );
    assert_eq!(traced, "intercept_ok\n");
}
