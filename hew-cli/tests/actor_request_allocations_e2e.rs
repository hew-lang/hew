//! A request to an actor allocates a bounded number of heap blocks.
//!
//! An actor runs an unmeasured warm-up to settle one-time allocations, then
//! takes five paired `(long - short)` deltas across 512 requests and prints the
//! minimum raw delta. Driving the asks from an actor on one worker fixes the
//! order of every turn, while taking the minimum across repeated samples filters
//! out occasional 1–2 block incidental process-wide runtime allocations without
//! masking a sustained +1 allocation/request regression (+512 blocks on every
//! sample). The bound is an exact-multiplication upper limit.

mod support;

use support::{hew_command, require_codegen, run_bounded_command};

const MAX_ALLOCATIONS_PER_REQUEST: u64 = 11;
const DELTA_REQUESTS: u64 = 512;

const SOURCE: &str = r#"
actor Counter {
    var count: i64;
    receive fn increment() -> i64 {
        count += 1;
        count
    }
}

extern "C" {
    fn hew_memory_alloc_count() -> u64;
}

actor Driver {
    var unused: i64;
    receive fn asks(counter: Counter, count: i64) -> u64 {
        let before = unsafe { hew_memory_alloc_count() };
        var sum = 0;
        for _ in 0..count {
            match counter.increment() {
                .Ok(value) => { sum += value; }
                .Err(_) => panic("counter request failed"),
            }
        }
        let after = unsafe { hew_memory_alloc_count() };
        after - before
    }
}

fn run(driver: Driver, counter: Counter, count: i64) -> u64 {
    match driver.asks(counter, count) {
        .Ok(value) => value,
        .Err(_) => panic("driver request failed"),
    }
}

fn main() {
    let counter = spawn Counter { count: 0 };
    let driver = spawn Driver { unused: 0 };
    let _ = run(driver, counter, 64);
    var best: u64 = 0;
    for i in 0..5 {
        let short = run(driver, counter, 64);
        let long = run(driver, counter, 576);
        let delta = long - short;
        if i == 0 || delta < best {
            best = delta;
        }
    }
    println(f"{best}");
}
"#;

#[test]
fn actor_request_allocations_stay_bounded() {
    require_codegen();
    let dir = support::tempdir();
    let path = dir.path().join("actor_request_allocations.hew");
    std::fs::write(&path, SOURCE).unwrap();
    let mut command = hew_command();
    command
        .arg("run")
        .arg(&path)
        .current_dir(dir.path())
        .env("HEW_WORKERS", "1")
        .env_remove("HEW_DETERMINISTIC");
    let output = run_bounded_command(command, "hew run actor_request_allocations.hew");
    let stdout = String::from_utf8_lossy(&output.stdout);
    assert!(
        output.status.success(),
        "fixture should run; stdout: {stdout}\nstderr: {}",
        String::from_utf8_lossy(&output.stderr),
    );
    let delta: u64 = stdout
        .trim()
        .parse()
        .expect("raw allocation delta across 512 requests");
    let budget = MAX_ALLOCATIONS_PER_REQUEST * DELTA_REQUESTS;
    assert!(
        delta > 0,
        "allocation delta across {DELTA_REQUESTS} requests was zero"
    );
    assert!(
        delta <= budget,
        "{DELTA_REQUESTS} actor requests allocated {delta} blocks ({} per request); the bound is {MAX_ALLOCATIONS_PER_REQUEST} per request ({budget} total)",
        delta / DELTA_REQUESTS,
    );
}
