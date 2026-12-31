//! A completion call to a local actor stays within the HEW-SPEC-2026 §1.3
//! budget of at most 2 heap allocations, end to end.
//!
//! A driver actor asks a counter actor from inside its own turn, so every ask
//! runs through the ordinary stackful wait, the request envelope, the reply
//! channel, the handler's invocation and its reply publication. Each reply
//! shape (scalar, unit, a plain record wider than the inline reply buffer and
//! a heap string) is measured separately: after an unmeasured warm-up, the
//! fixture prints five paired samples of 64 and 576 asks, and the test takes
//! the median of the signed `(long - short)` deltas across 512 asks. Driving
//! the asks from an actor on one worker fixes the order of every turn;
//! pairing cancels per-turn setup, and the median discards an occasional
//! process-wide runtime allocation in either window without masking a
//! sustained +1 allocation per ask (+512 blocks on every sample).
//!
//! The `main_*` cases ask from `main`, whose thread is never the worker's, so
//! each record one side makes and the other releases crosses threads, and the
//! reply is usually not ready when `main` first looks for it.
//!
//! The decorated case binds once outside the sample so each scalar ask
//! measures the cost of carrying the snapshot through delivery.
//!
//! A calibration case that allocates one string per iteration proves the
//! counter is connected, so an all-zero reading cannot pass silently.

use crate::support;

use support::{hew_command, require_codegen, run_bounded_command};

/// HEW-SPEC-2026 §1.3: heap allocations per local completion call.
const MAX_ALLOCATIONS_PER_REQUEST: i64 = 2;
const DELTA_REQUESTS: i64 = 512;

const SOURCE: &str = r#"
const TENANT: MetaKey<i64> = MetaKey.new();

type Quad {
    a: i64;
    b: i64;
    c: i64;
    d: i64;
}

actor Counter {
    var count: i64;
    var label: string;
    receive fn increment() -> i64 {
        count += 1;
        count
    }
    receive fn touch() {
        count += 1;
    }
    receive fn quad() -> Quad {
        count += 1;
        Quad { a: count, b: count + 1, c: count + 2, d: count + 3 }
    }
    receive fn name() -> string {
        count += 1;
        label
    }
}

extern "C" {
    fn hew_memory_alloc_count() -> u64;
}

actor Driver {
    var tag: string;

    receive fn scalar(counter: Counter, count: i64) -> u64 {
        let before = unsafe { hew_memory_alloc_count() };
        var sum = 0;
        for _ in 0..count {
            match counter.increment() {
                .Ok(value) => { sum += value; }
                .Err(_) => panic("counter request failed"),
            }
        }
        let after = unsafe { hew_memory_alloc_count() };
        if sum <= 0 {
            panic("scalar replies were lost");
        }
        after - before
    }

    receive fn decorated(counter: Counter, count: i64) -> u64 {
        with (TENANT: 42) {
            let before = unsafe { hew_memory_alloc_count() };
            for _ in 0..count {
                match counter.increment() {
                    .Ok(_) => {}
                    .Err(_) => panic("decorated request failed"),
                }
            }
            let after = unsafe { hew_memory_alloc_count() };
            after - before
        }
    }

    receive fn unit(counter: Counter, count: i64) -> u64 {
        let before = unsafe { hew_memory_alloc_count() };
        for _ in 0..count {
            match counter.touch() {
                .Ok(_) => {}
                .Err(_) => panic("counter request failed"),
            }
        }
        let after = unsafe { hew_memory_alloc_count() };
        after - before
    }

    receive fn record(counter: Counter, count: i64) -> u64 {
        let before = unsafe { hew_memory_alloc_count() };
        var sum = 0;
        for _ in 0..count {
            match counter.quad() {
                .Ok(q) => { sum += q.d - q.a; }
                .Err(_) => panic("counter request failed"),
            }
        }
        let after = unsafe { hew_memory_alloc_count() };
        if sum != 3 * count {
            panic("record replies were corrupted");
        }
        after - before
    }

    receive fn text(counter: Counter, count: i64) -> u64 {
        let before = unsafe { hew_memory_alloc_count() };
        var sum = 0;
        for _ in 0..count {
            match counter.name() {
                .Ok(s) => { sum += s.len(); }
                .Err(_) => panic("counter request failed"),
            }
        }
        let after = unsafe { hew_memory_alloc_count() };
        if sum <= 0 {
            panic("string replies were lost");
        }
        after - before
    }

    receive fn calibrate(count: i64) -> u64 {
        let before = unsafe { hew_memory_alloc_count() };
        var sum = 0;
        for i in 0..count {
            let s = f"{tag}{i}";
            sum += s.len();
        }
        let after = unsafe { hew_memory_alloc_count() };
        if sum <= 0 {
            panic("calibration strings were lost");
        }
        after - before
    }
}

fn measure(driver: Driver, counter: Counter, shape: string, count: i64) -> u64 {
    if shape == "scalar" {
        match driver.scalar(counter, count) {
            .Ok(value) => value,
            .Err(_) => panic("driver request failed"),
        }
    } else if shape == "decorated" {
        match driver.decorated(counter, count) {
            .Ok(value) => value,
            .Err(_) => panic("driver request failed"),
        }
    } else if shape == "unit" {
        match driver.unit(counter, count) {
            .Ok(value) => value,
            .Err(_) => panic("driver request failed"),
        }
    } else if shape == "record" {
        match driver.record(counter, count) {
            .Ok(value) => value,
            .Err(_) => panic("driver request failed"),
        }
    } else if shape == "text" {
        match driver.text(counter, count) {
            .Ok(value) => value,
            .Err(_) => panic("driver request failed"),
        }
    } else {
        match driver.calibrate(count) {
            .Ok(value) => value,
            .Err(_) => panic("driver request failed"),
        }
    }
}

fn sample(driver: Driver, counter: Counter, shape: string) {
    let _ = measure(driver, counter, shape, 64);
    for _ in 0..5 {
        let short = measure(driver, counter, shape, 64);
        let long = measure(driver, counter, shape, 576);
        println(f"SAMPLE {shape} {short} {long}");
    }
}

fn main() {
    let counter = spawn Counter {
        count: 0,
        label: "a reply string well past any inline reply width",
    };
    let driver = spawn Driver { tag: "a calibration string past any inline width " };
    for shape in ["calibrate", "scalar", "unit", "record", "text", "decorated"] {
        sample(driver, counter, shape);
    }
    // One warm-up batch, then the paired samples. `main` asks in its own body.
    for round in 0..6 {
        var counts: Vec<u64> = Vec.new();
        for count in [64, 576] {
            let start = unsafe { hew_memory_alloc_count() };
            for _ in 0..count {
                let _ = counter.increment().expect("scalar");
            }
            let scalar = unsafe { hew_memory_alloc_count() };
            for _ in 0..count {
                let _ = counter.quad().expect("record");
            }
            let record = unsafe { hew_memory_alloc_count() };
            for _ in 0..count {
                let _ = counter.name().expect("text");
            }
            let text = unsafe { hew_memory_alloc_count() };
            counts.push(scalar - start);
            counts.push(record - scalar);
            counts.push(text - record);
        }
        if round > 0 {
            println(f"SAMPLE main_scalar {counts[0]} {counts[3]}");
            println(f"SAMPLE main_record {counts[1]} {counts[4]}");
            println(f"SAMPLE main_text {counts[2]} {counts[5]}");
        }
    }
}
"#;

const SAMPLES: usize = 5;

/// The median signed `(long - short)` delta of each shape's samples.
fn parse_deltas(stdout: &str) -> std::collections::BTreeMap<String, i64> {
    let mut samples: std::collections::BTreeMap<String, Vec<i64>> =
        std::collections::BTreeMap::new();
    for line in stdout.lines() {
        let Some(rest) = line.trim().strip_prefix("SAMPLE ") else {
            continue;
        };
        let fields: Vec<&str> = rest.split_whitespace().collect();
        assert_eq!(fields.len(), 3, "malformed SAMPLE line: {line:?}");
        let count = |field: &str| -> i64 {
            field
                .parse()
                .unwrap_or_else(|_| panic!("malformed SAMPLE count: {line:?}"))
        };
        samples
            .entry(fields[0].to_string())
            .or_default()
            .push(count(fields[2]) - count(fields[1]));
    }
    samples
        .into_iter()
        .map(|(shape, mut deltas)| {
            assert_eq!(
                deltas.len(),
                SAMPLES,
                "{shape} printed {} samples, expected {SAMPLES}",
                deltas.len()
            );
            deltas.sort_unstable();
            (shape, deltas[SAMPLES / 2])
        })
        .collect()
}

#[test]
fn local_asks_stay_within_two_allocations() {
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
    let deltas = parse_deltas(&stdout);

    let calibration = deltas
        .get("calibrate")
        .copied()
        .unwrap_or_else(|| panic!("missing calibration delta in:\n{stdout}"));
    // The counter is process-wide: an allocation on another thread inside a
    // short window lowers the paired delta by one, so the calibration proves
    // only that the counter is connected, not an exact count.
    assert!(
        calibration > DELTA_REQUESTS / 2,
        "calibration made {DELTA_REQUESTS} heap strings but the allocation counter moved by \
         {calibration}; the counter is not measuring this process"
    );

    // The counter is process-wide, so the main thread waking at a window's
    // edge can move one sample by a block. A metadata snapshot that allocated
    // per ask would add at least DELTA_REQUESTS.
    let decorated = deltas.get("decorated").copied().unwrap_or_default();
    let scalar = deltas.get("scalar").copied().unwrap_or_default();
    assert!(
        (decorated - scalar).abs() < DELTA_REQUESTS,
        "carrying a metadata snapshot must not allocate per ask: {decorated} decorated \
         against {scalar} scalar allocations over {DELTA_REQUESTS} asks"
    );
    let budget = MAX_ALLOCATIONS_PER_REQUEST * DELTA_REQUESTS;
    for shape in [
        "scalar",
        "unit",
        "record",
        "text",
        "decorated",
        "main_scalar",
        "main_record",
        "main_text",
    ] {
        let delta = deltas
            .get(shape)
            .copied()
            .unwrap_or_else(|| panic!("missing {shape} delta in:\n{stdout}"));
        eprintln!("{shape} median of {delta} allocations over {DELTA_REQUESTS} local asks");
        assert!(
            delta <= budget,
            "{DELTA_REQUESTS} local asks with {shape} replies allocated a median {delta} blocks \
             ({} per ask); HEW-SPEC-2026 §1.3 allows {MAX_ALLOCATIONS_PER_REQUEST} per ask \
             ({budget} total)",
            delta / DELTA_REQUESTS,
        );
    }
}
