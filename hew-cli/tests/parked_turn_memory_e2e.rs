//! Parked turns stay within the HEW-SPEC-2026 §1.3 8 KB memory budget.
//!
//! An actor on one worker (`HEW_WORKERS=1`) parks turns at two scales after a
//! warm-up pass that settles thread-local pools, sampling
//! `hew_memory_bytes_live()` (and, on Linux, synchronous physical RSS from
//! `/proc/self/smaps_rollup`) once every turn is deterministically parked.
//! Running the measurer on the sole worker thread guarantees every forked turn
//! has already parked before the measurer resumes, with zero wall-clock sleeps.
//! Both stackless (`semaphore.acquire()`) and stackful (`sleep`, on stack-switch
//! targets; resumable fallback on targets without stack switching) parked turns
//! are measured in separate fresh processes so freed heap pages from one path
//! never mask physical RSS growth in the other, verified against the emitted
//! LLVM IR so neither lowering path can silently regress, and cleanly released
//! before exit.

mod support;

use std::process::Command;
use support::{hew_command, require_codegen, run_bounded_command};

/// HEW-SPEC-2026 §1.3 upper bound on memory held per parked turn.
const MAX_BYTES_PER_PARKED_TURN: u64 = 8192;
const DELTA_TURNS: u64 = 128;

const SOURCE: &str = r#"
import std.fs;
import std.os;
import std.semaphore;

extern "C" {
    fn hew_memory_bytes_live() -> u64;
}

fn read_smaps_rollup() -> string {
    match fs.read("/proc/self/smaps_rollup") {
        .Ok(text) => text,
        .Err(_) => "",
    }
}

fn park_stackless(consume arrived: semaphore.Semaphore, consume release: semaphore.Semaphore) {
    arrived.release();
    release.acquire();
    arrived.close();
    release.close();
}

fn release_scope(consume gate: semaphore.Semaphore) {
    gate.acquire();
    gate.close();
    panic("release parked turns");
}

fn park_stackful(consume arrived: semaphore.Semaphore) {
    arrived.release();
    arrived.close();
    sleep(60000ms);
}

actor Measurer {
    var unused: i64;

    receive fn measure_stackless(count: i64, label: string) -> u64 {
        let arrived = semaphore.new(0).expect("valid permit count");
        let gate_sem = semaphore.new(0).expect("valid permit count");
        var live: u64 = 0;
        var smaps = "";
        scope {
            for _ in 0..count {
                let a = arrived.clone();
                let r = gate_sem.clone();
                let _ = fork park_stackless(a, r);
            }
            for _ in 0..count {
                arrived.acquire();
            }
            live = unsafe { hew_memory_bytes_live() };
            smaps = read_smaps_rollup();
            for _ in 0..count {
                gate_sem.release();
            }
        };
        arrived.close();
        gate_sem.close();
        if label != "" {
            println(f"LIVE {label} {live}");
            if smaps != "" {
                println(f"SMAPS_BEGIN {label}");
                println(smaps);
                println(f"SMAPS_END {label}");
            }
        }
        live
    }

    receive fn measure_stackful(count: i64, label: string) -> u64 {
        let arrived = semaphore.new(0).expect("valid permit count");
        let gate_sem = semaphore.new(0).expect("valid permit count");
        var live: u64 = 0;
        var smaps = "";
        scope {
            for _ in 0..count {
                let a = arrived.clone();
                let _ = fork park_stackful(a);
            }
            let g = gate_sem.clone();
            let _ = fork release_scope(g);
            for _ in 0..count {
                arrived.acquire();
            }
            live = unsafe { hew_memory_bytes_live() };
            smaps = read_smaps_rollup();
            gate_sem.release();
        } handle failure {
        };
        arrived.close();
        gate_sem.close();
        if label != "" {
            println(f"LIVE {label} {live}");
            if smaps != "" {
                println(f"SMAPS_BEGIN {label}");
                println(smaps);
                println(f"SMAPS_END {label}");
            }
        }
        live
    }
}

fn run_stackless(measurer: Measurer, count: i64, label: string) -> u64 {
    match measurer.measure_stackless(count, label) {
        .Ok(value) => value,
        .Err(_) => panic("measure_stackless failed"),
    }
}

fn run_stackful(measurer: Measurer, count: i64, label: string) -> u64 {
    match measurer.measure_stackful(count, label) {
        .Ok(value) => value,
        .Err(_) => panic("measure_stackful failed"),
    }
}

fn main() {
    let measurer = spawn Measurer { unused: 0 };

    // Warm up thread-local pools (coroutine frame cache depth = 32, dispatch
    // registries, fiber stacks) before sampling two scales above pool depth.
    // Run each lowering path in its own process so freed heap pages from one
    // measurement cannot mask physical RSS growth in the other.
    let args = os.args();
    let mode = match args.get(1) {
        .Some(value) => value,
        .None => panic("expected stackless or stackful mode argument"),
    };
    if mode == "stackless" {
        let _ = run_stackless(measurer, 64, "");
        let _ = run_stackless(measurer, 64, "stackless_low");
        let _ = run_stackless(measurer, 192, "stackless_high");
    } else if mode == "stackful" {
        let _ = run_stackful(measurer, 64, "");
        let _ = run_stackful(measurer, 64, "stackful_low");
        let _ = run_stackful(measurer, 192, "stackful_high");
    } else {
        panic(f"unknown mode: {mode}");
    }
}
"#;

#[cfg(target_os = "linux")]
#[derive(Default)]
/// Memory counters parsed from `/proc/self/smaps_rollup`, in bytes.
struct SmapsSample {
    rss: Option<u64>,
    anonymous: Option<u64>,
    private_dirty: Option<u64>,
    anon_huge: Option<u64>,
}

#[derive(Default)]
struct Measurements {
    live: std::collections::BTreeMap<String, u64>,
    #[cfg(target_os = "linux")]
    smaps: std::collections::BTreeMap<String, SmapsSample>,
}

#[cfg(target_os = "linux")]
fn parse_kb_field(line: &str, prefix: &str) -> Option<u64> {
    let rest = line.strip_prefix(prefix)?;
    let parts: Vec<&str> = rest.split_whitespace().collect();
    assert_eq!(parts.len(), 2, "unexpected {prefix} line: {line:?}");
    assert_eq!(
        parts[1], "kB",
        "expected kB unit in {prefix} line: {line:?}"
    );
    let kb: u64 = parts[0].parse().expect("smaps kB value");
    Some(kb * 1024)
}

fn parse_measurements(stdout: &str) -> Measurements {
    let mut out = Measurements::default();
    let mut current_smaps: Option<String> = None;
    for line in stdout.lines() {
        let trimmed = line.trim();
        if let Some(rest) = trimmed.strip_prefix("LIVE ") {
            let parts: Vec<&str> = rest.split_whitespace().collect();
            assert_eq!(parts.len(), 2, "unexpected LIVE line: {line:?}");
            let bytes: u64 = parts[1].parse().expect("live bytes");
            let prev = out.live.insert(parts[0].to_string(), bytes);
            assert!(prev.is_none(), "duplicate LIVE label {}", parts[0]);
        } else if let Some(label) = trimmed.strip_prefix("SMAPS_BEGIN ") {
            assert!(current_smaps.is_none(), "nested SMAPS_BEGIN: {line:?}");
            current_smaps = Some(label.to_string());
        } else if let Some(label) = trimmed.strip_prefix("SMAPS_END ") {
            assert_eq!(
                current_smaps.as_deref(),
                Some(label),
                "mismatched SMAPS_END: {line:?}"
            );
            current_smaps = None;
        } else if let Some(label) = current_smaps.as_deref() {
            #[cfg(target_os = "linux")]
            {
                let sample = out.smaps.entry(label.to_string()).or_default();
                if let Some(bytes) = parse_kb_field(trimmed, "Rss:") {
                    assert!(
                        sample.rss.replace(bytes).is_none(),
                        "duplicate Rss for {label}"
                    );
                } else if let Some(bytes) = parse_kb_field(trimmed, "Anonymous:") {
                    assert!(
                        sample.anonymous.replace(bytes).is_none(),
                        "duplicate Anonymous for {label}"
                    );
                } else if let Some(bytes) = parse_kb_field(trimmed, "Private_Dirty:") {
                    assert!(
                        sample.private_dirty.replace(bytes).is_none(),
                        "duplicate Private_Dirty for {label}"
                    );
                } else if let Some(bytes) = parse_kb_field(trimmed, "AnonHugePages:") {
                    assert!(
                        sample.anon_huge.replace(bytes).is_none(),
                        "duplicate AnonHugePages for {label}"
                    );
                }
            }
            #[cfg(not(target_os = "linux"))]
            let _ = label;
        }
    }
    assert!(current_smaps.is_none(), "unterminated SMAPS block");
    out
}

#[cfg(target_os = "linux")]
fn host_page_size() -> u64 {
    // SAFETY: `sysconf(_SC_PAGESIZE)` has no preconditions.
    let size = unsafe { libc::sysconf(libc::_SC_PAGESIZE) };
    u64::try_from(size)
        .ok()
        .filter(|size| *size > 0)
        .unwrap_or(4096)
}

fn assert_within_budget(measurements: &Measurements, kind: &str, stdout: &str) {
    let budget = MAX_BYTES_PER_PARKED_TURN * DELTA_TURNS;
    let low = *measurements
        .live
        .get(&format!("{kind}_low"))
        .unwrap_or_else(|| panic!("missing {kind}_low live bytes in:\n{stdout}"));
    let high = *measurements
        .live
        .get(&format!("{kind}_high"))
        .unwrap_or_else(|| panic!("missing {kind}_high live bytes in:\n{stdout}"));
    assert!(
        high > low,
        "{kind} high-scale live bytes ({high}) should exceed low-scale ({low})"
    );
    let delta = high - low;
    eprintln!("{kind} live heap grew by {delta} bytes over {DELTA_TURNS} parked turns");
    assert!(
        delta <= budget,
        "{kind} parked turns grew live heap by {delta} bytes over {DELTA_TURNS} turns ({low} -> {high}, {} B/turn); HEW-SPEC-2026 §1.3 budget is {MAX_BYTES_PER_PARKED_TURN} bytes/turn ({budget} bytes total)",
        delta / DELTA_TURNS,
    );

    #[cfg(target_os = "linux")]
    {
        let page = host_page_size();
        let low_sample = measurements
            .smaps
            .get(&format!("{kind}_low"))
            .unwrap_or_else(|| panic!("missing {kind}_low smaps in:\n{stdout}"));
        let high_sample = measurements
            .smaps
            .get(&format!("{kind}_high"))
            .unwrap_or_else(|| panic!("missing {kind}_high smaps in:\n{stdout}"));
        // Use `Anonymous:` from `/proc/self/smaps_rollup` rather than total `Rss:`:
        // it counts every resident fiber-stack page, heap page, and anonymous mmap
        // synchronously while excluding clean file-backed `.text`/`.so` page-cache
        // demand paging that does not belong to parked turns.
        let anon_low = low_sample
            .anonymous
            .unwrap_or_else(|| panic!("missing {kind}_low Anonymous in:\n{stdout}"));
        let anon_high = high_sample
            .anonymous
            .unwrap_or_else(|| panic!("missing {kind}_high Anonymous in:\n{stdout}"));
        assert!(
            anon_high > anon_low,
            "{kind} high-scale anonymous RSS ({anon_high}) should exceed low-scale ({anon_low})"
        );
        let anon_delta = anon_high - anon_low;
        eprintln!(
            "{kind} anonymous RSS grew by {anon_delta} bytes over {DELTA_TURNS} parked turns"
        );
        // On 4 KiB pages, both stackless and stackful parked turns must fit
        // strictly within HEW-SPEC-2026 §1.3's 8 KiB physical memory budget.
        // On larger-page kernels (e.g. 16 KiB / 64 KiB AArch64), each
        // stackful fiber holds at least one hardware stack page plus heap.
        let anon_budget = if page <= 4096 {
            budget
        } else if kind == "stackful" {
            (page + MAX_BYTES_PER_PARKED_TURN) * DELTA_TURNS
        } else {
            budget + page
        };
        assert!(
            anon_delta <= anon_budget,
            "{kind} parked turns grew physical anonymous RSS by {anon_delta} bytes over {DELTA_TURNS} turns \
             ({anon_low} -> {anon_high}, {} B/turn, page size {page} B); budget is {anon_budget} bytes total \
             (live heap delta={delta} B [{} B/turn], Rss={:?} -> {:?}, Private_Dirty={:?} -> {:?}, AnonHugePages={:?} -> {:?})",
            anon_delta / DELTA_TURNS,
            delta / DELTA_TURNS,
            low_sample.rss,
            high_sample.rss,
            low_sample.private_dirty,
            high_sample.private_dirty,
            low_sample.anon_huge,
            high_sample.anon_huge,
        );
    }
}

#[test]
fn parked_turns_stay_within_8kb_memory_budget() {
    require_codegen();
    let dir = support::tempdir();
    let source_path = dir.path().join("parked_turn_memory.hew");
    let bin_path = dir.path().join(if cfg!(windows) {
        "parked_turn_memory.exe"
    } else {
        "parked_turn_memory"
    });
    let ir_path = bin_path.with_extension("ll");
    std::fs::write(&source_path, SOURCE).unwrap();

    // Build with `--opt-level 2` (matching release Hew codegen frame sizes) and
    // retain LLVM IR so the test verifies stackless vs. stackful lowering.
    let mut build = hew_command();
    build
        .arg("build")
        .arg("--opt-level")
        .arg("2")
        .arg("--emit-llvm")
        .arg(&source_path)
        .arg("-o")
        .arg(&bin_path)
        .current_dir(dir.path());
    let build_output = run_bounded_command(build, "hew build --opt-level 2 parked_turn_memory.hew");
    assert!(
        build_output.status.success(),
        "fixture should build; stdout: {}\nstderr: {}",
        String::from_utf8_lossy(&build_output.stdout),
        String::from_utf8_lossy(&build_output.stderr),
    );

    let ir = std::fs::read_to_string(&ir_path).expect("emitted LLVM IR");
    assert!(
        ir.contains("__hew_fn_park_stackless$resume.resume"),
        "park_stackless should lower as a resumable coroutine",
    );
    // Match `hew_cabi::stack_switch::stackful_polls`: only x86_64/aarch64 on
    // Linux, macOS, and FreeBSD lower ordinary waiting calls through
    // `hew_stackful_wait`; other targets (such as Windows) use resumable
    // lowering for both functions.
    let host_supports_stack_switch = cfg!(all(
        any(target_arch = "x86_64", target_arch = "aarch64"),
        any(
            target_os = "linux",
            target_os = "macos",
            target_os = "freebsd"
        ),
    ));
    if host_supports_stack_switch {
        assert!(
            !ir.contains("__hew_fn_park_stackful$resume"),
            "park_stackful must stay on the stackful lowering path, not a resumable coroutine",
        );
        assert!(
            ir.contains("__hew_fn_park_stackful") && ir.contains("@hew_stackful_wait("),
            "park_stackful should lower through hew_stackful_wait",
        );
    } else {
        assert!(
            ir.contains("__hew_fn_park_stackful$resume.resume"),
            "park_stackful should lower as a resumable coroutine on targets without stack switching",
        );
    }

    for kind in ["stackless", "stackful"] {
        let mut run = Command::new(&bin_path);
        run.arg(kind)
            .current_dir(dir.path())
            .env("HEW_WORKERS", "1")
            .env_remove("HEW_DETERMINISTIC");
        let output = run_bounded_command(run, format!("run parked_turn_memory {kind}"));
        let stdout = String::from_utf8_lossy(&output.stdout);
        assert!(
            output.status.success(),
            "fixture ({kind}) should run; stdout: {stdout}\nstderr: {}",
            String::from_utf8_lossy(&output.stderr),
        );

        let measurements = parse_measurements(&stdout);
        assert_within_budget(&measurements, kind, &stdout);
    }
}

const IDLE_DEEP_SOURCE: &str = r#"
// 16 turns recurse deeply, wait, and the program goes idle.
import std.fs;
import std.semaphore;
fn anon_kb() -> i64 {
    match fs.read("/proc/self/smaps_rollup") {
        .Ok(text) => { for line in text.split("\n") { if line.starts_with("Anonymous:") { return line.replace("Anonymous:", "").replace("kB", "").trim().to_int().expect("kB"); } } -1 },
        .Err(_) => -1,
    }
}
fn deep(n: i64) -> i64 { if n == 0 { return 0; } let below = deep(n - 1); (below * 3 + n) % 1000003 }
fn waiter(consume arrived: semaphore.Semaphore) -> i64 { let v = deep(9000); arrived.release(); arrived.close(); sleep(1500ms); v }
fn main() {
    let arrived = semaphore.new(0).expect("s");
    let before = anon_kb();
    var t = 0;
    scope {
        var ts = Vec.new();
        for _ in 0..16 { let a = arrived.clone(); ts.push(fork waiter(a)); }
        for _ in 0..16 { arrived.acquire(); }
        sleep(500ms);
        println(f"idle growth_kb={anon_kb() - before}");
        while !ts.is_empty() { t += await ts.remove(0); }
    };
    arrived.close();
    println(f"total {t}");
}
"#;

const BUSY_DEEP_BUDGET_SOURCE: &str = r#"
import std.fs;
import std.os;
import std.semaphore;

fn anon_kb() -> i64 {
    match fs.read("/proc/self/smaps_rollup") {
        .Ok(text) => {
            for line in text.split("\n") {
                if line.starts_with("Anonymous:") {
                    let digits = line.replace("Anonymous:", "").replace("kB", "").trim();
                    match digits.to_int() { .Ok(v) => { return v; }, .Err(_) => { return -1; } }
                }
            }
            -1
        },
        .Err(_) => -1,
    }
}

fn deep(n: i64) -> i64 {
    if n == 0 { return 0; }
    let below = deep(n - 1);
    (below * 3 + n) % 1000003
}

fn waiter(consume arrived: semaphore.Semaphore, depth: i64) {
    let v = deep(depth);
    if v == -1 { println("no"); }
    arrived.release();
    arrived.close();
    sleep(60000ms);
}

fn release_scope(consume gate: semaphore.Semaphore) {
    gate.acquire();
    gate.close();
    panic("release");
}

actor M {
    var unused: i64;
    receive fn go(count: i64, depth: i64, spins: i64) -> i64 {
        let arrived = semaphore.new(0).expect("s");
        let gate = semaphore.new(0).expect("s");
        let before = anon_kb();
        var after = 0;
        var later = 0;
        scope {
            for _ in 0..count { let a = arrived.clone(); let _ = fork waiter(a, depth); }
            let g = gate.clone();
            let _ = fork release_scope(g);
            for _ in 0..count { arrived.acquire(); }
            after = anon_kb();
            var x = 0;
            for i in 0..spins { x = (x * 31 + i) % 1000003; }
            if x == -1 { println("x"); }
            later = anon_kb();
            gate.release();
        } handle failure { };
        arrived.close();
        gate.close();
        println(f"turns={count} depth={depth} growth_kb={after - before} after_compute_kb={later - before}");
        0
    }
}

fn main() {
    let m = spawn M { unused: 0 };
    let args = os.args();
    let n = (args.get(1) ?? "16").to_int().expect("a number");
    let d = (args.get(2) ?? "9000").to_int().expect("a number");
    let s = (args.get(3) ?? "100000").to_int().expect("a number");
    let _ = m.go(n, d, s);
}
"#;

#[cfg(target_os = "linux")]
fn parse_key_i64(stdout: &str, key: &str) -> i64 {
    let prefix = format!("{key}=");
    for token in stdout.split_whitespace() {
        if let Some(rest) = token.strip_prefix(&prefix) {
            return rest
                .parse()
                .unwrap_or_else(|e| panic!("bad {key} value {rest:?}: {e}\n{stdout}"));
        }
    }
    panic!("missing {prefix} in stdout:\n{stdout}");
}

#[test]
fn deep_waiting_turns_stay_bounded_when_idle() {
    require_codegen();
    let dir = support::tempdir();
    let source_path = dir.path().join("idle_deep.hew");
    let bin_path = dir.path().join(if cfg!(windows) {
        "idle_deep.exe"
    } else {
        "idle_deep"
    });
    std::fs::write(&source_path, IDLE_DEEP_SOURCE).unwrap();

    let mut build = hew_command();
    build
        .arg("build")
        .arg("--opt-level")
        .arg("2")
        .arg(&source_path)
        .arg("-o")
        .arg(&bin_path)
        .current_dir(dir.path());
    let build_output = run_bounded_command(build, "hew build --opt-level 2 idle_deep.hew");
    assert!(
        build_output.status.success(),
        "idle_deep should build; stdout: {}\nstderr: {}",
        String::from_utf8_lossy(&build_output.stdout),
        String::from_utf8_lossy(&build_output.stderr),
    );

    let mut run = Command::new(&bin_path);
    run.current_dir(dir.path())
        .env("HEW_WORKERS", "1")
        .env_remove("HEW_DETERMINISTIC");
    let output = run_bounded_command(run, "run idle_deep");
    let stdout = String::from_utf8_lossy(&output.stdout);
    assert!(
        output.status.success(),
        "idle_deep should run; stdout: {stdout}\nstderr: {}",
        String::from_utf8_lossy(&output.stderr),
    );

    #[cfg(target_os = "linux")]
    {
        let growth_kb = parse_key_i64(&stdout, "growth_kb");
        let page_kb = i64::try_from(host_page_size() / 1024).unwrap_or(4);
        // On 4 KiB pages main stays near ~200 KiB; without trimming/idle flush
        // 16 deep turns retain ~11 MiB.
        let max_kb = 2048.max(page_kb * 32);
        eprintln!("idle_deep growth_kb={growth_kb} (limit {max_kb} KiB)");
        assert!(
            growth_kb <= max_kb,
            "16 deep waiting turns held {growth_kb} KiB after going idle (limit {max_kb} KiB):\n{stdout}"
        );
    }
}

#[test]
fn deep_waiting_turns_stay_bounded_while_worker_stays_busy() {
    require_codegen();
    let dir = support::tempdir();
    let source_path = dir.path().join("budget_deep.hew");
    let bin_path = dir.path().join(if cfg!(windows) {
        "budget_deep.exe"
    } else {
        "budget_deep"
    });
    std::fs::write(&source_path, BUSY_DEEP_BUDGET_SOURCE).unwrap();

    let mut build = hew_command();
    build
        .arg("build")
        .arg("--opt-level")
        .arg("2")
        .arg(&source_path)
        .arg("-o")
        .arg(&bin_path)
        .current_dir(dir.path());
    let build_output = run_bounded_command(build, "hew build --opt-level 2 budget_deep.hew");
    assert!(
        build_output.status.success(),
        "budget_deep should build; stdout: {}\nstderr: {}",
        String::from_utf8_lossy(&build_output.stdout),
        String::from_utf8_lossy(&build_output.stderr),
    );

    let mut run = Command::new(&bin_path);
    run.current_dir(dir.path())
        .env("HEW_WORKERS", "1")
        .env_remove("HEW_DETERMINISTIC");
    let output = run_bounded_command(run, "run budget_deep");
    let stdout = String::from_utf8_lossy(&output.stdout);
    assert!(
        output.status.success(),
        "budget_deep should run; stdout: {stdout}\nstderr: {}",
        String::from_utf8_lossy(&output.stderr),
    );

    #[cfg(target_os = "linux")]
    {
        let growth_kb = parse_key_i64(&stdout, "growth_kb");
        let after_compute_kb = parse_key_i64(&stdout, "after_compute_kb");
        let page_kb = i64::try_from(host_page_size() / 1024).unwrap_or(4);
        // 16 deep turns must trim immediately when parking, even while the
        // worker never sleeps; without the shallow-limit check they hold ~11 MiB.
        let max_kb = 2048.max(page_kb * 32);
        eprintln!(
            "budget_deep growth_kb={growth_kb} after_compute_kb={after_compute_kb} (limit {max_kb} KiB)"
        );
        assert!(
            growth_kb <= max_kb && after_compute_kb <= max_kb,
            "16 deep waiting turns held growth_kb={growth_kb} after_compute_kb={after_compute_kb} while worker stayed busy (limit {max_kb} KiB):\n{stdout}"
        );
    }
}
