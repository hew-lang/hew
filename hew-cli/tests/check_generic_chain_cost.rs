//! Checking a ring of generic functions, each calling the next twice with its
//! type arguments in a different order, costs memory in proportion to the
//! call paths through the ring once. Solving the ring again for every path
//! that returns to its first function costs about ten times as much.
#![cfg(target_os = "linux")]

mod support;

use std::fmt::Write as _;
use std::fs;
use std::os::unix::process::CommandExt as _;
use std::process::Command;

use support::{describe_output, hew_binary};

/// The functions in the ring.
const RING: usize = 7;
/// Peak resident memory allowed for the check, in kilobytes. The check takes
/// about 160 MB, and about 1.4 GB when each path solves the ring again.
const PEAK_RSS_LIMIT_KB: i64 = 512 * 1024;
/// Address space a check may map, in bytes. A check without the instance
/// limit stops here within seconds instead of taking the machine's memory.
const ADDRESS_SPACE_LIMIT: libc::rlim_t = 2 * 1024 * 1024 * 1024;

fn ring_source() -> String {
    let mut source = String::from("type Item { n: i64; }\n");
    for index in 0..RING {
        let next = (index + 1) % RING;
        writeln!(
            source,
            "fn f{index}<A: Clone + Send, B: Clone + Send>(a: A, b: B, n: i64) -> i64 {{\n    \
             let x = a.clone();\n    var t: i64 = 0;\n    \
             for v in gen {{ let _k = x; yield 1; }} {{ t += v; }}"
        )
        .unwrap();
        if next == 0 {
            writeln!(
                source,
                "    if n > 0 {{ t += f0(b.clone(), a.clone(), n - 1); }}"
            )
            .unwrap();
        } else {
            writeln!(
                source,
                "    if n > 0 {{ t += f{next}(b.clone(), a.clone(), n - 1); \
                 t += f{next}(a.clone(), a.clone(), n - 1); }}"
            )
            .unwrap();
        }
        source.push_str("    t\n}\n");
    }
    source.push_str("fn main() {\n    println(f0(Item { n: 1 }, Item { n: 2 }, 2));\n}\n");
    source
}

fn children_peak_rss_kb() -> i64 {
    // SAFETY: `getrusage` fills the zeroed record it is handed.
    unsafe {
        let mut usage: libc::rusage = std::mem::zeroed();
        assert_eq!(libc::getrusage(libc::RUSAGE_CHILDREN, &raw mut usage), 0);
        usage.ru_maxrss
    }
}

/// One function over four type parameters that calls itself twice with its
/// arguments in different orders, each a fresh copy. The orders it reaches,
/// each with values of its own, have no bound the checker can follow.
const PERMUTING_RECURSION: &str = "\
fn drain<A: Clone, B: Clone, C: Clone, D: Clone>(a: A, b: B, c: C, d: D, n: i64) -> i64 {
    var total: i64 = 0;
    let head = a.clone();
    for v in gen { let _keep = head; yield 1; } { total += v; }
    if n > 0 {
        total += drain(b.clone(), c.clone(), d.clone(), a.clone(), n - 1);
        total += drain(b.clone(), a.clone(), c.clone(), d.clone(), n - 1);
    }
    total
}
fn main() { println(drain(1, \"two\", 3.0, true, 2)); }
";

/// Check `source` in at most `ADDRESS_SPACE_LIMIT` of address space.
fn check(source: &str) -> std::process::Output {
    let dir = support::tempdir();
    let path = dir.path().join("main.hew");
    fs::write(&path, source).expect("write the program");
    let mut check = Command::new(hew_binary());
    check.arg("check").arg(&path);
    // SAFETY: `setrlimit` is async-signal-safe and reads only its argument.
    unsafe {
        check.pre_exec(|| {
            let limit = libc::rlimit {
                rlim_cur: ADDRESS_SPACE_LIMIT,
                rlim_max: ADDRESS_SPACE_LIMIT,
            };
            if libc::setrlimit(libc::RLIMIT_AS, &raw const limit) == 0 {
                Ok(())
            } else {
                Err(std::io::Error::last_os_error())
            }
        });
    }
    check.output().expect("hew binary must run")
}

// One test, so that the peak of one check is not read as the other's.
#[test]
fn checking_generic_recursion_stays_within_its_memory_bound() {
    let ring = check(&ring_source());
    assert!(
        ring.status.success(),
        "the ring must check: {}",
        describe_output(&ring)
    );
    let peak = children_peak_rss_kb();
    assert!(
        peak < PEAK_RSS_LIMIT_KB,
        "checking the ring took {peak} kB of resident memory, over the {PEAK_RSS_LIMIT_KB} kB bound"
    );

    let refused = check(PERMUTING_RECURSION);
    let stderr = String::from_utf8_lossy(&refused.stderr);
    assert!(
        refused.status.code().is_some_and(|code| code != 0)
            && stderr.contains("E_LIMIT_SPECIALIZATION"),
        "the recursion must be refused at its instance limit: {}",
        describe_output(&refused)
    );
    let peak = children_peak_rss_kb();
    assert!(
        peak < PEAK_RSS_LIMIT_KB,
        "refusing the recursion took {peak} kB of resident memory, over the \
         {PEAK_RSS_LIMIT_KB} kB bound"
    );
}
