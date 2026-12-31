//! Caller-frame map probe cleanup under cancellation and callback crashes.
//!
//! Verifies at both O0 and O2 with `HEW_OBSERVE=1` (`heap.allocations_total`
//! == `heap.frees_total` and zero net `heap.live_bytes` growth) that:
//! 1. An authored `Hash` that suspends mid-rehash while a map is growing and
//!    is cancelled releases the staged resize buffer and all map/key/value
//!    owners without leaking.
//! 2. A crash (`panic`) inside an authored `Eq` (both without and with a staged
//!    growth buffer) releases the probe's staged buffer and all owners without
//!    leaking.

use crate::support;

use std::process::Command;
use support::{describe_output, hew_binary, require_codegen, run_bounded_command, tempdir};

const SUSPEND_HASH_CANCEL_GROW_SOURCE: &str = r#"
import std.observe;
import std.semaphore;

actor Signal {
    let ready: semaphore.Semaphore;

    receive fn notify() {
        ready.release();
    }

    receive fn idle() {}
}

type GrowKey {
    id: i64;
    label: string;
    armed: Rc<bool>;
    signal: Signal;
}

impl Hash for GrowKey {
    fn hash(self) -> i64 {
        // Trigger on an existing key mid-rehash while the 32-slot growth buffer
        // is staged in the caller-frame probe.
        if self.armed.get() && self.id == 5 {
            let _local = f"hash-suspend-{self.label}";
            mailbox(self.signal, on_full: .Reject).notify().expect("signal notify");
            loop {}
        }
        self.id
    }
}

impl Eq for GrowKey {
    fn eq(self, other: GrowKey) -> bool {
        self.id == other.id
    }
}

fn insert_until_growth_suspends(signal: Signal) {
    let armed = Rc.new(false);
    var m: HashMap<GrowKey, string> = HashMap.new();
    // 11 entries fill the initial 16-slot table to its 75% growth threshold.
    for i in 0..11 {
        m.insert(
            GrowKey { id: i, label: f"grow-key-{i}", armed: armed.clone(), signal },
            f"grow-val-{i}",
        );
    }
    armed.set(true);
    // The 12th insertion stages a 32-slot resize buffer and rehashes the 11
    // existing keys; key 5 suspends in `loop {}` mid-rehash while `staged == 1`.
    m.insert(
        GrowKey { id: 11, label: f"grow-key-11", armed: armed.clone(), signal },
        f"grow-val-11",
    );
    panic("growth insert should have been cancelled while suspended");
}

fn wait_and_cancel(consume ready: semaphore.Semaphore) {
    ready.acquire();
    ready.close();
    panic("cancel mid-growth rehash");
}

fn run_one_round(signal: Signal, ready: semaphore.Semaphore) {
    var cancelled = false;
    scope {
        let _ = fork insert_until_growth_suspends(signal);
        let _ = fork wait_and_cancel(ready.clone());
    } handle failure {
        cancelled = true;
    };
    assert(cancelled);
}

actor Driver {
    var unused: i64;

    receive fn measure() {
        let ready = semaphore.new(0).expect("semaphore");
        let signal = spawn Signal { ready: ready.clone() };
        // Warm one-time runtime/pool state before measuring steady-state balance.
        for _ in 0..8 {
            run_one_round(signal, ready);
        }
        signal.idle().expect("signal idle before");
        let allocs_before = observe.read("heap.allocations_total").expect("HEW_OBSERVE=1");
        let frees_before = observe.read("heap.frees_total").expect("HEW_OBSERVE=1");
        let live_before = observe.read("heap.live_bytes").expect("HEW_OBSERVE=1");
        for _ in 0..32 {
            run_one_round(signal, ready);
        }
        signal.idle().expect("signal idle after");
        let allocs_after = observe.read("heap.allocations_total").expect("HEW_OBSERVE=1");
        let frees_after = observe.read("heap.frees_total").expect("HEW_OBSERVE=1");
        let live_after = observe.read("heap.live_bytes").expect("HEW_OBSERVE=1");
        stop(signal);
        stopped(signal);
        ready.close();
        let allocs = allocs_after - allocs_before;
        let frees = frees_after - frees_before;
        let live_delta = live_after - live_before;
        println(f"METRICS allocs={allocs} frees={frees} live_delta={live_delta}");
    }
}

fn main() {
    let driver = spawn Driver { unused: 0 };
    driver.measure().expect("measure");
    stop(driver);
    stopped(driver);
}
"#;

const AUTHORED_EQ_CRASH_SOURCE: &str = r#"
import std.observe;

type CrashEqKey {
    id: i64;
    label: string;
    boom: bool;
}

impl Hash for CrashEqKey {
    fn hash(self) -> i64 {
        0
    }
}

impl Eq for CrashEqKey {
    fn eq(self, other: CrashEqKey) -> bool {
        if self.boom || other.boom {
            let _note = f"eq-crash-{self.label}-{other.label}";
            panic("boom in authored Eq");
        }
        self.id == other.id
    }
}

fn crash_eq_steady() {
    var m: HashMap<CrashEqKey, string> = HashMap.new();
    for i in 0..3 {
        m.insert(CrashEqKey { id: i, label: f"steady-{i}", boom: false }, f"val-{i}");
    }
    m.insert(CrashEqKey { id: 99, label: f"boom-steady", boom: true }, f"val-boom");
    panic("steady Eq crash should have aborted insert");
}

fn crash_eq_during_growth() {
    var m: HashMap<CrashEqKey, string> = HashMap.new();
    for i in 0..11 {
        m.insert(CrashEqKey { id: i, label: f"grow-{i}", boom: false }, f"val-{i}");
    }
    // Triggers a 32-slot staged resize, rehashes all 11 keys into bucket 0,
    // then crashes inside `Eq` while the staged resize buffer is live.
    m.insert(CrashEqKey { id: 99, label: f"boom-grow", boom: true }, f"val-boom");
    panic("growth Eq crash should have aborted insert");
}

fn run_one_round() {
    var steady_crashed = false;
    scope {
        let _ = fork crash_eq_steady();
    } handle failure {
        steady_crashed = true;
    };
    assert(steady_crashed);

    var growth_crashed = false;
    scope {
        let _ = fork crash_eq_during_growth();
    } handle failure {
        growth_crashed = true;
    };
    assert(growth_crashed);
}

actor Driver {
    var unused: i64;

    receive fn measure() {
        for _ in 0..4 {
            run_one_round();
        }
        let allocs_before = observe.read("heap.allocations_total").expect("HEW_OBSERVE=1");
        let frees_before = observe.read("heap.frees_total").expect("HEW_OBSERVE=1");
        let live_before = observe.read("heap.live_bytes").expect("HEW_OBSERVE=1");
        for _ in 0..16 {
            run_one_round();
        }
        let allocs_after = observe.read("heap.allocations_total").expect("HEW_OBSERVE=1");
        let frees_after = observe.read("heap.frees_total").expect("HEW_OBSERVE=1");
        let live_after = observe.read("heap.live_bytes").expect("HEW_OBSERVE=1");
        let allocs = allocs_after - allocs_before;
        let frees = frees_after - frees_before;
        let live_delta = live_after - live_before;
        println(f"METRICS allocs={allocs} frees={frees} live_delta={live_delta}");
    }
}

fn main() {
    let driver = spawn Driver { unused: 0 };
    driver.measure().expect("measure");
    stop(driver);
    stopped(driver);
}
"#;

fn run_leak_checked_case(name: &str, source: &str) {
    require_codegen();
    for opt in ["0", "2"] {
        let dir = tempdir();
        let input = dir.path().join(format!("{name}.hew"));
        std::fs::write(&input, source).expect("write test fixture");
        let binary = hew_testutil::compiled_binary_path(dir.path(), &format!("{name}-O{opt}"));

        let mut compile_cmd = Command::new(hew_binary());
        compile_cmd
            .arg("build")
            .arg(&input)
            .args(["--opt-level", opt, "-o"])
            .arg(&binary);
        let built = run_bounded_command(compile_cmd, format!("build {name} O{opt}"));
        assert!(built.status.success(), "{}", describe_output(&built));

        let mut run = Command::new(&binary);
        run.env("HEW_OBSERVE", "1")
            .env("HEW_WORKERS", "1")
            .env("HEW_SPIN", "0")
            .env_remove("HEW_PPROF")
            .env_remove("HEW_PROF_OUTPUT")
            .env_remove("HEW_OBSERVE_RECORD");
        let output = run_bounded_command(run, format!("run {name} O{opt}"));
        assert!(
            output.status.success(),
            "{name} at O{opt} failed:\n{}",
            describe_output(&output)
        );

        let stdout = String::from_utf8_lossy(&output.stdout);
        let line = stdout
            .lines()
            .find(|l| l.starts_with("METRICS "))
            .unwrap_or_else(|| panic!("missing METRICS line at O{opt}; stdout:\n{stdout}"));
        let mut allocs = None;
        let mut frees = None;
        let mut live_delta = None;
        for token in line.split_whitespace().skip(1) {
            let (k, v) = token
                .split_once('=')
                .unwrap_or_else(|| panic!("malformed token {token} in {line}"));
            let parsed: i64 = v
                .parse()
                .unwrap_or_else(|e| panic!("bad integer {v} for {k}: {e}"));
            match k {
                "allocs" => allocs = Some(parsed),
                "frees" => frees = Some(parsed),
                "live_delta" => live_delta = Some(parsed),
                _ => {}
            }
        }
        let allocs = allocs.expect("allocs metric");
        let frees = frees.expect("frees metric");
        let live_delta = live_delta.expect("live_delta metric");
        assert!(
            allocs > 0,
            "{name} at O{opt} must exercise heap allocations ({line})"
        );
        assert_eq!(allocs, frees, "{name} at O{opt} leaked allocations: {line}");
        assert_eq!(live_delta, 0, "{name} at O{opt} leaked live bytes: {line}");
    }
}

#[test]
fn authored_hash_suspends_cancels_mid_growth_without_leaks() {
    run_leak_checked_case(
        "map_probe_hash_cancel_growth",
        SUSPEND_HASH_CANCEL_GROW_SOURCE,
    );
}

#[test]
fn authored_eq_crash_releases_probe_and_entries_without_leaks() {
    run_leak_checked_case("map_probe_eq_crash", AUTHORED_EQ_CRASH_SOURCE);
}
