//! A turn gives way at a poll or a wait, except across a C function that called
//! back into Hew.
#![cfg(unix)]

mod support;

use std::process::Command;
use support::{describe_output, hew_binary, require_codegen, run_bounded_command, tempdir};

fn build_and_run_both_opts(name: &str, source: &str, link_lib: &std::path::Path) -> String {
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
        build.arg("--link-lib").arg(link_lib);
        let output = run_bounded_command(build, format!("build {name} O{opt}"));
        assert!(output.status.success(), "{}", describe_output(&output));

        let modes = [
            ("worker1", "HEW_WORKERS", "1"),
            ("deterministic", "HEW_DETERMINISTIC", ""),
        ];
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
    // A task calls a foreign C function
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
        let out = build_and_run_both_opts("task_c_callback", source, &lib_path);
        assert_eq!(
            out, "ok=161970 saw=0 violations=0\n",
            "unwind tables: {unwind_tables}"
        );
    }
}

/// A turn that may never park costs no error, only the other work's time.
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

// Forked from a task, both are ready before the one worker runs either.
fn share_looping() -> i64 {
    scope {
        let a = fork looping();
        let b = fork looping();
        await a + await b
    }
}

fn share_waiting() -> i64 {
    scope {
        let a = fork waiting();
        let b = fork waiting();
        await a + await b
    }
}

fn main() {
    scope {
        let pair = fork share_looping();
        println(f"looping={await pair}");
    };
    scope {
        let pair = fork share_waiting();
        println(f"waiting={await pair}");
    };
}
"#;
    let out = build_and_run_both_opts("sharing", source, &lib_path);
    assert_eq!(out, "looping=3\nwaiting=3\n");
}
