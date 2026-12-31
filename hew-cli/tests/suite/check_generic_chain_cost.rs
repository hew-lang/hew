//! Checking a ring of generic functions, each calling the next twice with its
//! type arguments in a different order, costs memory in proportion to the
//! call paths through the ring once. Solving the ring again for every path
//! that returns to its first function costs about ten times as much.
#![cfg(target_os = "linux")]

use crate::support;

use std::fmt::Write as _;
use std::fs;
use std::process::Command;

use support::{describe_output, hew_binary};

/// The functions in the ring.
const RING: usize = 7;
/// Peak resident memory allowed for the check, in kilobytes. The check takes
/// about 160 MB, and about 1.4 GB when each path solves the ring again.
const PEAK_RSS_LIMIT_KB: i64 = 512 * 1024;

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

/// Functions that never call themselves, each calling the next twice with its
/// arguments in both orders. The last is reached by 2^39 paths.
fn chain_source() -> String {
    let mut source = String::new();
    for index in 0..40 {
        writeln!(
            source,
            "fn f{index}<A: Clone, B: Clone>(a: A, b: B, n: i64) -> i64 {{\n    \
             let x = a.clone();\n    var t: i64 = 0;\n    \
             for v in gen {{ let _k = x; yield 1; }} {{ t += v; }}"
        )
        .unwrap();
        if index < 39 {
            let next = index + 1;
            writeln!(
                source,
                "    if n > 0 {{ t += f{next}(a.clone(), b.clone(), n - 1); \
                 t += f{next}(b.clone(), a.clone(), n - 1); }}"
            )
            .unwrap();
        }
        source.push_str("    t\n}\n");
    }
    source.push_str("fn main() {\n    println(f0(1, \"x\", 2));\n}\n");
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

#[test]
fn checking_a_generic_ring_stays_within_its_memory_bound() {
    assert_check_stays_small(&ring_source());
}

#[test]
fn checking_a_generic_chain_stays_within_its_memory_bound() {
    assert_check_stays_small(&chain_source());
}

fn assert_check_stays_small(source: &str) {
    let dir = support::tempdir();
    let path = dir.path().join("main.hew");
    fs::write(&path, source).expect("write the program");
    // Unbounded, the check would take the machine's memory: stop it at 4 GB.
    let output = Command::new("sh")
        .args(["-c", "ulimit -v 4194304; exec \"$0\" check \"$1\""])
        .arg(hew_binary())
        .arg(&path)
        .output()
        .expect("hew binary must run");
    assert!(
        output.status.success(),
        "the program must check: {}",
        describe_output(&output)
    );
    let peak = children_peak_rss_kb();
    assert!(
        peak < PEAK_RSS_LIMIT_KB,
        "the check took {peak} kB of resident memory, over the {PEAK_RSS_LIMIT_KB} kB bound"
    );
}
