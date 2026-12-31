//! End-to-end tests for task and root `TurnBase` safety across nested callers,
//! runtime callbacks, foreign C callbacks, `join`/`select` in actor handlers,
//! and generators inside tasks (O0 and O2).

use crate::support;

use std::process::Command;
use support::{describe_output, hew_binary, require_codegen, run_bounded_command, tempdir};

fn build_and_run_both_opts(name: &str, source: &str, link_lib: Option<&std::path::Path>) -> String {
    require_codegen();
    let directory = tempdir();
    let input = directory.path().join(format!("{name}.hew"));
    std::fs::write(&input, source).unwrap();
    let mut first_stdout = None;
    for opt in ["0", "2"] {
        let binary =
            hew_testutil::compiled_binary_path(directory.path(), &format!("{name}-o{opt}"));
        let mut build = Command::new(hew_binary());
        build
            .arg("build")
            .arg(&input)
            .args(["--opt-level", opt, "-o"])
            .arg(&binary);
        if let Some(lib) = link_lib {
            build.arg("--link-lib").arg(lib);
        }
        let output = run_bounded_command(build, format!("build {name} O{opt}"));
        assert!(output.status.success(), "{}", describe_output(&output));

        let mut modes = vec![
            ("worker1", "HEW_WORKERS", "1"),
            ("deterministic", "HEW_DETERMINISTIC", ""),
        ];
        // A probe library watches for a turn that leaves its frame behind on
        // the one worker thread; other programs also run on several.
        if link_lib.is_none() {
            modes.push(("worker4", "HEW_WORKERS", "4"));
        }
        for (mode, env_key, env_val) in modes {
            let mut run = Command::new(&binary);
            run.env(env_key, env_val);
            if mode == "worker1" {
                run.env("HEW_SPIN", "0");
            }
            let output = run_bounded_command(run, format!("run {name} O{opt} ({mode})"));
            assert!(output.status.success(), "{}", describe_output(&output));
            assert!(output.stderr.is_empty(), "{}", describe_output(&output));
            let stdout = String::from_utf8_lossy(&output.stdout).into_owned();
            if let Some(expected) = &first_stdout {
                assert_eq!(
                    &stdout, expected,
                    "{name} output diverged at O{opt} ({mode})"
                );
            } else {
                first_stdout = Some(stdout);
            }
        }
    }
    first_stdout.unwrap()
}

#[test]
fn task_inside_runtime_callback_and_generator_in_task() {
    let source = r#"import std.sort;

actor Counter {
    var total: i64;

    receive fn add(n: i64) -> i64 {
        total += n;
        total
    }
}

gen fn countdown(n: i64) -> i64 {
    var i = n;
    while i > 0 {
        yield i;
        i -= 1;
    }
}

fn spin_sum(limit: i64) -> i64 {
    var i: i64 = 0;
    var acc: i64 = 0;
    while i < limit {
        acc += i % 7;
        i += 1;
    }
    acc
}

fn run_sort_callback(counter: Counter) -> i64 {
    var xs: Vec<i64> = [9, 3, 7, 1, 8, 2, 6, 4, 5, 0];
    let sorted = sort.sort_by(xs, |a, b| {
        let _ = spin_sum(4500);
        a < b
    });
    let first = sorted[0];
    let last = sorted[sorted.len() - 1];
    let _ = counter.add(last - first).expect("counter");
    last - first
}

fn run_generator_in_task(counter: Counter) -> i64 {
    var sum: i64 = 0;
    for v in countdown(6) {
        let _ = counter.add(v).expect("counter");
        sum += v;
    }
    sum
}

fn main() {
    let counter = spawn Counter { total: 0 };
    scope {
        let a = fork run_sort_callback(counter);
        let b = fork run_generator_in_task(counter);
        let c = fork spin_sum(9000);
        let ra = await a;
        let rb = await b;
        let rc = await c;
        println(f"sort={ra} gen={rb} spin={rc}");
    };
    let final_total = counter.add(0).expect("final");
    println(f"total={final_total}");
    stop(counter);
    stopped(counter);
}
"#;
    let out = build_and_run_both_opts("task_callback_and_gen", source, None);
    assert_eq!(out, "sort=9 gen=21 spin=26995\ntotal=30\n");
}

/// A generator resumes inside its task's turn, between two polls of the
/// task itself. The runtime checks each remembered answer in debug builds, so
/// a resume that claimed the base of the stack would abort here.
#[test]
fn generator_that_polls_inside_a_waiting_task() {
    let source = r#"fn spin(n: i64) -> i64 {
    var i: i64 = 0;
    var acc: i64 = 0;
    while i < n {
        acc += i % 7;
        i += 1;
    }
    acc
}

gen fn numbers(n: i64) -> i64 {
    var i: i64 = 0;
    while i < n {
        let s = spin(9000);
        yield i + s - s;
        i += 1;
    }
}

fn total() -> i64 {
    var t: i64 = 0;
    for v in numbers(8) {
        t += v;
        sleep(1ms);
        t += spin(9000) % 2;
    }
    t
}

fn main() {
    scope {
        let a = fork total();
        let b = fork total();
        let c = fork spin(3000000);
        println(f"{await a} {await b} {await c}");
    };
}
"#;
    let out = build_and_run_both_opts("generator_polls_in_task", source, None);
    assert_eq!(out, "36 36 8999994\n");
}

#[test]
fn join_and_select_inside_actor_handler() {
    let source = r#"import std.stream;

actor Worker {
    var factor: i64;

    receive fn compute(x: i64) -> i64 {
        var i: i64 = 0;
        var acc: i64 = 0;
        while i < 4500 {
            acc += (i + x) % 5;
            i += 1;
        }
        x * factor + (acc % 10)
    }
}

actor Coordinator {
    var worker: Worker;

    receive fn run_join_and_select(seed: i64) -> i64 {
        var joined: i64 = 0;
        scope {
            let t1 = fork worker.compute(seed + 1).expect("w1");
            let t2 = fork worker.compute(seed + 2).expect("w2");
            let t3 = fork worker.compute(seed + 3).expect("w3");
            let results = await [t1, t2, t3];
            for r in results {
                joined += r;
            }
        };

        let (tx_fast, rx_fast): (stream.Sink<i64>, stream.Stream<i64>) =
            stream.pipe(1).expect("fast pipe");
        let (tx_slow, rx_slow): (stream.Sink<i64>, stream.Stream<i64>) =
            stream.pipe(1).expect("slow pipe");
        var picked: i64 = 0;
        scope {
            let _sender = fork {
                tx_fast.send(100 + seed).expect("send fast");
                tx_fast.close();
                tx_slow.close();
                0
            };
            picked = select {
                v from rx_fast.recv() => match v {
                    .Some(n) => n,
                    .None => -1,
                },
                v from rx_slow.recv() => match v {
                    .Some(n) => n,
                    .None => -2,
                },
            };
        };
        joined + picked
    }
}

fn main() {
    let w = spawn Worker { factor: 10 };
    let c = spawn Coordinator { worker: w };
    let r1 = c.run_join_and_select(1).expect("r1");
    let r2 = c.run_join_and_select(5).expect("r2");
    println(f"r1={r1} r2={r2}");
    stop(c);
    stopped(c);
    stop(w);
    stopped(w);
}
"#;
    let out = build_and_run_both_opts("handler_join_select", source, None);
    assert_eq!(out, "r1=191 r2=315\n");
}

#[cfg(unix)]
fn build_staticlib(
    directory: &std::path::Path,
    name: &str,
    source: &str,
    unwind_tables: bool,
) -> std::path::PathBuf {
    let rs_path = directory.join(format!("{name}.rs"));
    let lib_path = directory.join(format!("lib{name}.a"));
    std::fs::write(&rs_path, source).unwrap();
    let mut rustc = Command::new("rustc");
    rustc
        .args([
            "--edition=2021",
            "--crate-type=staticlib",
            "-C",
            "panic=abort",
            "-O",
        ])
        .arg(format!("-Cforce-unwind-tables={unwind_tables}"))
        .arg(&rs_path)
        .arg("-o")
        .arg(&lib_path);
    let output = run_bounded_command(rustc, format!("build {name} staticlib"));
    assert!(output.status.success(), "{}", describe_output(&output));
    lib_path
}

#[cfg(unix)]
#[test]
fn task_runtime_clone_callback_never_parks_across_hook_frame() {
    require_codegen();
    let directory = tempdir();
    let fixture_rs = r#"use std::sync::atomic::{AtomicBool, AtomicI64, Ordering};

static IN_HOOK: AtomicBool = AtomicBool::new(false);
static VIOLATIONS: AtomicI64 = AtomicI64::new(0);

#[no_mangle]
pub extern "C" fn probe_enter_hook() {
    IN_HOOK.store(true, Ordering::SeqCst);
}

#[no_mangle]
pub extern "C" fn probe_leave_hook() {
    IN_HOOK.store(false, Ordering::SeqCst);
}

#[no_mangle]
pub extern "C" fn probe_check_from_sibling() -> i64 {
    if IN_HOOK.load(Ordering::SeqCst) {
        VIOLATIONS.fetch_add(1, Ordering::SeqCst);
        1
    } else {
        0
    }
}

#[no_mangle]
pub extern "C" fn probe_violations() -> i64 {
    VIOLATIONS.load(Ordering::SeqCst)
}
"#;
    let lib_path = build_staticlib(directory.path(), "hook_probe", fixture_rs, true);

    // Changing a shared Vec<Item> invokes the authored `Clone::clone` through
    // `hew_coro_run_hook` -> `poll_root(..., None)` on the task's fiber stack.
    // The loop exceeds the safepoint budget so `may_park_here` fires; it must
    // refuse to park across the runtime hook frame, so the sibling task on the
    // same single worker never observes `IN_HOOK == true`.
    let source = r#"extern "C" {
    fn probe_enter_hook();
    fn probe_leave_hook();
    fn probe_check_from_sibling() -> i64;
    fn probe_violations() -> i64;
}

type Item {
    v: i64;
}

impl Clone for Item {
    fn clone(self) -> Item {
        unsafe { probe_enter_hook() };
        var i: i64 = 0;
        var acc: i64 = 0;
        while i < 5500 {
            acc += i % 7;
            i += 1;
        }
        unsafe { probe_leave_hook() };
        Item { v: self.v + (acc % 10) }
    }
}

fn clone_task() -> i64 {
    var xs: Vec<Item> = [Item { v: 1 }, Item { v: 2 }, Item { v: 3 }];
    var total: i64 = 0;
    var r: i64 = 0;
    while r < 3 {
        var ys = xs.clone();
        ys.push(Item { v: 0 });
        total += ys[0].v + ys[1].v + ys[2].v;
        r += 1;
    }
    total
}

fn sibling_observer() -> i64 {
    var saw: i64 = 0;
    var i: i64 = 0;
    while i < 12000 {
        saw += unsafe { probe_check_from_sibling() };
        i += 1;
    }
    saw
}

fn main() {
    scope {
        let a = fork clone_task();
        let b = fork sibling_observer();
        let ra = await a;
        let rb = await b;
        let v = unsafe { probe_violations() };
        println(f"cloned={ra} saw={rb} violations={v}");
    };
}
"#;
    let out = build_and_run_both_opts("task_hook_callback", source, Some(&lib_path));
    assert_eq!(out, "cloned=63 saw=0 violations=0\n");
}

#[cfg(unix)]
#[test]
fn task_calling_c_function_calling_back_into_hew() {
    require_codegen();
    let directory = tempdir();
    let fixture_rs = r#"use std::sync::atomic::{AtomicBool, AtomicI64, Ordering};

static IN_FOREIGN: AtomicBool = AtomicBool::new(false);
static VIOLATIONS: AtomicI64 = AtomicI64::new(0);

unsafe extern "C" {
    fn hew_inner(n: i64) -> i64;
}

#[no_mangle]
#[inline(never)]
pub extern "C" fn c_call_hew(n: i64) -> i64 {
    IN_FOREIGN.store(true, Ordering::SeqCst);
    let result = unsafe { hew_inner(n) };
    IN_FOREIGN.store(false, Ordering::SeqCst);
    result
}

#[no_mangle]
pub extern "C" fn c_observe_foreign_from_sibling() -> i64 {
    if IN_FOREIGN.load(Ordering::SeqCst) {
        VIOLATIONS.fetch_add(1, Ordering::SeqCst);
        1
    } else {
        0
    }
}

#[no_mangle]
pub extern "C" fn c_foreign_violations() -> i64 {
    VIOLATIONS.load(Ordering::SeqCst)
}
"#;
    // A task running at `TurnBase` calls a foreign C function
    // (`c_call_hew`) which calls back into Hew (`hew_inner`),
    // where a loop exceeds the safepoint budget so `hew_stackful_poll` runs.
    // `may_park_here` must refuse to park across the foreign C frame, so the
    // sibling task on `HEW_WORKERS=1` never observes `IN_FOREIGN == true`.
    let source = r#"extern "C" {
    fn c_call_hew(n: i64) -> i64;
    fn c_observe_foreign_from_sibling() -> i64;
    fn c_foreign_violations() -> i64;
}

fn spin(n: i64) -> i64 {
    var i: i64 = 0;
    var acc: i64 = 0;
    while i < n {
        acc += i % 7;
        i += 1;
    }
    acc
}

#[export]
fn hew_inner(n: i64) -> i64 {
    spin(n)
}

fn caller_task() -> i64 {
    var ok: i64 = 0;
    var round: i64 = 0;
    while round < 3 {
        ok += spin(9000);
        ok += unsafe { c_call_hew(9000) };
        round += 1;
    }
    ok
}

fn sibling_observer() -> i64 {
    var saw: i64 = 0;
    var i: i64 = 0;
    while i < 12000 {
        saw += unsafe { c_observe_foreign_from_sibling() };
        i += 1;
    }
    saw
}

fn main() {
    scope {
        let a = fork caller_task();
        let b = fork sibling_observer();
        let ra = await a;
        let rb = await b;
        let violations = unsafe { c_foreign_violations() };
        println(f"ok={ra} saw={rb} violations={violations}");
    };
}
"#;
    // Without unwind tables a walk of the stack ends at the C frame.
    for unwind_tables in [true, false] {
        let name = format!("c_cb_fixture_{unwind_tables}");
        let lib_path = build_staticlib(directory.path(), &name, fixture_rs, unwind_tables);
        let out = build_and_run_both_opts("task_c_callback", source, Some(&lib_path));
        assert_eq!(
            out, "ok=161970 saw=0 violations=0\n",
            "unwind tables: {unwind_tables}"
        );
    }
}

/// A turn that may never park costs no error, only the other work's time.
#[cfg(unix)]
#[test]
fn tasks_that_loop_or_wait_share_one_worker() {
    require_codegen();
    let directory = tempdir();
    let fixture_rs = r#"use std::sync::atomic::{AtomicI64, Ordering};

static INSIDE: AtomicI64 = AtomicI64::new(0);

#[no_mangle]
pub extern "C" fn probe_enter() -> i64 {
    INSIDE.fetch_add(1, Ordering::SeqCst) + 1
}

#[no_mangle]
pub extern "C" fn probe_leave() {
    INSIDE.fetch_sub(1, Ordering::SeqCst);
}
"#;
    let lib_path = build_staticlib(directory.path(), "sharing_probe", fixture_rs, true);
    let source = r#"extern "C" {
    fn probe_enter() -> i64;
    fn probe_leave();
}

fn spin(n: i64) -> i64 {
    var i: i64 = 0;
    var acc: i64 = 0;
    while i < n {
        acc += i % 7;
        i += 1;
    }
    acc
}

fn looping() -> i64 {
    let inside = unsafe { probe_enter() };
    let _ = spin(100000);
    unsafe { probe_leave() };
    inside
}

fn waiting() -> i64 {
    let inside = unsafe { probe_enter() };
    sleep(20ms);
    unsafe { probe_leave() };
    inside
}

fn main() {
    scope {
        let a = fork looping();
        let b = fork looping();
        println(f"looping={await a + await b}");
    };
    scope {
        let a = fork waiting();
        let b = fork waiting();
        println(f"waiting={await a + await b}");
    };
}
"#;
    let out = build_and_run_both_opts("sharing", source, Some(&lib_path));
    assert_eq!(out, "looping=3\nwaiting=3\n");
}
