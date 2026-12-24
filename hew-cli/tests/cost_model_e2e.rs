//! Deterministic `N` vs `4N` end-to-end verification of the normative
//! HEW-SPEC-2026 §1.3 cost model (rows 1–7).
//!
//! Each test compiles a Hew program with `hew build --opt-level 2`, runs the
//! compiled binary in isolated processes at `N = 64` and `4N = 256` with
//! `HEW_OBSERVE=1` and `HEW_WORKERS=1`, and checks exact structural counter
//! invariants (`collection.detaches_total`, `collection.retains_total`,
//! `collection.copied_elements_total`, `collection.copied_bytes_total`,
//! `collection.traversed_slots_total`, `string.copied_bytes_total`, and
//! `heap.allocations_total`). Passing `N` on the command line and validating
//! exact runtime content checksums prevents LLVM `-O2` from constant-folding
//! or eliminating the measured operations.

mod support;

use std::collections::BTreeMap;
use std::path::{Path, PathBuf};
use std::process::Command;

use support::{assert_success, hew_command, require_codegen, run_bounded_command};

const SMALL_N: i64 = 64;
const LARGE_N: i64 = 256;
/// Times the driver of rows 6 and 7 repeats each send.
///
/// The driver is an actor on the only worker, so it runs in a fixed order with
/// the actor it calls and a send costs the same however busy the host is. An
/// ask from `main` does not: its cost depends on whether the reply is ready
/// when `main` first looks. The allocation counter covers the whole process,
/// and first uses add to it: the first round fills the record pools, `main`
/// waits once for the driver and the output thread makes its one buffer. Those
/// reach fewer rounds than there are, so the smallest count over the rounds is
/// the send's own cost.
const ACTOR_SEND_ROUNDS: usize = 8;

const OBSERVE_PREAMBLE: &str = r#"import std.observe;
import std.os;
import std.string;

type Snap {
    detaches: i64;
    retains: i64;
    copied_elements: i64;
    copied_bytes: i64;
    traversed_slots: i64;
    string_copied_bytes: i64;
    allocs: i64;
}

fn read_metric(name: string) -> i64 {
    observe.read(name).expect("hot tier must be enabled")
}

fn snap_before() -> Snap {
    let detaches = read_metric("collection.detaches_total");
    let retains = read_metric("collection.retains_total");
    let copied_elements = read_metric("collection.copied_elements_total");
    let copied_bytes = read_metric("collection.copied_bytes_total");
    let traversed_slots = read_metric("collection.traversed_slots_total");
    let string_copied_bytes = read_metric("string.copied_bytes_total");
    let allocs = read_metric("heap.allocations_total");
    Snap {
        detaches: detaches,
        retains: retains,
        copied_elements: copied_elements,
        copied_bytes: copied_bytes,
        traversed_slots: traversed_slots,
        string_copied_bytes: string_copied_bytes,
        allocs: allocs,
    }
}

fn snap_after() -> Snap {
    let allocs = read_metric("heap.allocations_total");
    let detaches = read_metric("collection.detaches_total");
    let retains = read_metric("collection.retains_total");
    let copied_elements = read_metric("collection.copied_elements_total");
    let copied_bytes = read_metric("collection.copied_bytes_total");
    let traversed_slots = read_metric("collection.traversed_slots_total");
    let string_copied_bytes = read_metric("string.copied_bytes_total");
    Snap {
        detaches: detaches,
        retains: retains,
        copied_elements: copied_elements,
        copied_bytes: copied_bytes,
        traversed_slots: traversed_slots,
        string_copied_bytes: string_copied_bytes,
        allocs: allocs,
    }
}

fn report(label: string, before: Snap, after: Snap, checksum: i64) {
    let d = after.detaches - before.detaches;
    let r = after.retains - before.retains;
    let ce = after.copied_elements - before.copied_elements;
    let cb = after.copied_bytes - before.copied_bytes;
    let ts = after.traversed_slots - before.traversed_slots;
    let sb = after.string_copied_bytes - before.string_copied_bytes;
    let a = after.allocs - before.allocs;
    println(f"CASE {label} detaches={d} retains={r} copied_elements={ce} copied_bytes={cb} traversed_slots={ts} string_copied_bytes={sb} allocs={a} checksum={checksum}");
}

fn parse_n() -> i64 {
    let args = os.args();
    (args[1]).to_int().expect("N argument")
}

fn parse_rounds() -> i64 {
    let args = os.args();
    (args[2]).to_int().expect("rounds argument")
}

fn make_vec(n: i64) -> Vec<i64> {
    var v: Vec<i64> = Vec.new();
    for i in 0..n {
        v.push(i);
    }
    v
}

fn make_map(n: i64) -> HashMap<i64, i64> {
    var m: HashMap<i64, i64> = HashMap.new();
    for i in 0..n {
        m.insert(i, i * 3 + 1);
    }
    m
}

fn make_set(n: i64) -> HashSet<i64> {
    var s: HashSet<i64> = HashSet.new();
    for i in 0..n {
        s.insert(i);
    }
    s
}

fn make_str(n: i64) -> string {
    var s = "";
    for _ in 0..n {
        s = s + "a";
    }
    s
}

fn sum_vec(v: Vec<i64>) -> i64 {
    var total = 0;
    for x in v {
        total += x;
    }
    total
}

fn sum_map_values(m: HashMap<i64, i64>) -> i64 {
    var total = 0;
    for (_k, val) in m {
        total += val;
    }
    total
}
"#;

const ROW1_BODY: &str = r#"
type Bundle {
    tag: i64;
    items: Vec<i64>;
}

fn passthrough_vec(v: Vec<i64>, expected: i64) -> Vec<i64> {
    if v.len() != expected {
        panic("unexpected vec len");
    }
    v
}

fn passthrough_map(m: HashMap<i64, i64>, expected: i64) -> HashMap<i64, i64> {
    if m.len() != expected {
        panic("unexpected map len");
    }
    m
}

fn passthrough_set(s: HashSet<i64>, expected: i64) -> HashSet<i64> {
    if s.len() != expected {
        panic("unexpected set len");
    }
    s
}

fn passthrough_str(s: string, expected: i64) -> string {
    if s.len() != expected {
        panic("unexpected string len");
    }
    s
}

fn passthrough_bundle(b: Bundle, expected: i64) -> Bundle {
    if b.items.len() != expected {
        panic("unexpected bundle len");
    }
    b
}

fn main() {
    let n = parse_n();

    // 1a. Vec<i64>: separate bind/pass/return/capture from `for`-iteration.
    {
        let v = make_vec(n);
        let b_ops = snap_before();
        let alias = v;
        let returned = passthrough_vec(alias, n);
        let reader = || {
            let last = returned.len() - 1;
            returned[0] + returned[last]
        };
        let cap = reader();
        let a_ops = snap_after();
        let ops_chk = cap + reader() + alias.len() + returned.len() + v.len();
        report("vec_ops", b_ops, a_ops, ops_chk);

        let b_iter = snap_before();
        var sum = 0;
        for x in v {
            sum += x;
        }
        let a_iter = snap_after();
        report("vec_iter", b_iter, a_iter, sum);
    }

    // 1b. HashMap<i64, i64>
    {
        let m = make_map(n);
        let b_ops = snap_before();
        let alias = m;
        let returned = passthrough_map(alias, n);
        let reader = || { returned.len() };
        let cap = reader();
        let a_ops = snap_after();
        let ops_chk = cap + reader() + alias.len() + returned.len() + m.len();
        report("map_ops", b_ops, a_ops, ops_chk);

        let b_iter = snap_before();
        var sum = 0;
        for (k, val) in m {
            sum += k + val;
        }
        let a_iter = snap_after();
        report("map_iter", b_iter, a_iter, sum);
    }

    // 1c. HashSet<i64>
    {
        let set = make_set(n);
        let b_ops = snap_before();
        let alias = set;
        let returned = passthrough_set(alias, n);
        let reader = || { returned.len() };
        let cap = reader();
        let a_ops = snap_after();
        let ops_chk = cap + reader() + alias.len() + returned.len() + set.len();
        report("set_ops", b_ops, a_ops, ops_chk);

        let b_iter = snap_before();
        var sum = 0;
        for x in set {
            sum += x;
        }
        let a_iter = snap_after();
        report("set_iter", b_iter, a_iter, sum);
    }

    // 1d. string
    {
        let s = make_str(n);
        let b_ops = snap_before();
        let alias = s;
        let returned = passthrough_str(alias, n);
        let reader = || { returned.len() };
        let cap = reader();
        let a_ops = snap_after();
        let ops_chk = cap + reader() + alias.len() + returned.len() + s.len();
        report("string_ops", b_ops, a_ops, ops_chk);

        let b_iter = snap_before();
        var count = 0;
        for _ch in s {
            count += 1;
        }
        let a_iter = snap_after();
        report("string_iter", b_iter, a_iter, count);
    }

    // 1e. Nested record holding Vec<i64>
    {
        let bundle = Bundle { tag: 7, items: make_vec(n) };
        let b_ops = snap_before();
        let alias = bundle;
        let returned = passthrough_bundle(alias, n);
        let reader = || { returned.tag + returned.items.len() };
        let cap = reader();
        let a_ops = snap_after();
        let ops_chk =
            cap + reader() + alias.items.len() + returned.items.len() + bundle.items.len();
        report("bundle_ops", b_ops, a_ops, ops_chk);

        let b_iter = snap_before();
        var sum = 0;
        for x in bundle.items {
            sum += x;
        }
        let a_iter = snap_after();
        report("bundle_iter", b_iter, a_iter, sum);
    }
}
"#;

const ROW2_BODY: &str = r#"
fn main() {
    let n = parse_n();
    let v = make_vec(n);
    let m = make_map(n);
    let set = make_set(n);
    let s = make_str(n);

    // Warm one-time runtime probe pools outside the measured bracket.
    let _warm_m = m.get(0);
    let _warm_s = set.contains(0);

    let b = snap_before();
    var acc = 0;
    for step in 0..16 {
        let idx = (step * (n / 16)) % n;
        acc += v[idx];
        acc += v.len();
        acc += m[idx];
        match m.get(idx) {
            .Some(val) => { acc += val; }
            .None => panic("missing map key"),
        }
        acc += m.len();
        acc += s.len();
        match s.get(idx) {
            .Some(_) => { acc += 1; }
            .None => panic("missing string char"),
        }
        if set.contains(idx) {
            acc += 1;
        }
        if !set.contains(n + step + 1) {
            acc += 1;
        }
        acc += set.len();
    }
    let a = snap_after();
    report("reads", b, a, acc);
}
"#;

const ROW3_BODY: &str = r#"
fn main() {
    let n = parse_n();

    // 3a. Amortized O(1) growth: N vs 4N consecutive pushes into a unique Vec<i64>.
    {
        var v: Vec<i64> = Vec.new();
        let b = snap_before();
        for i in 0..n {
            v.push(i);
        }
        let a = snap_after();
        report("vec_push_growth", b, a, sum_vec(v));
    }

    // 3b. Spare-capacity push onto a unique Vec<i64> performs 0 heap allocations.
    {
        var v = make_vec(n);
        for _ in 0..8 {
            let _ = v.pop();
        }
        let b = snap_before();
        for i in 0..8 {
            v.push(n - 8 + i);
        }
        let a = snap_after();
        report("vec_push_spare", b, a, sum_vec(v));
    }

    // 3c. Amortized O(1) growth: N vs 4N consecutive pushes through unique m[k].push(x).
    {
        var m: HashMap<i64, Vec<i64>> = HashMap.new();
        for k in 0..n {
            if k == n / 2 {
                let empty: Vec<i64> = Vec.new();
                m.insert(k, empty);
            } else {
                m.insert(k, [k]);
            }
        }
        let target = n / 2;
        let b = snap_before();
        for i in 0..n {
            m[target].push(i);
        }
        let a = snap_after();
        report("map_vec_push_growth", b, a, sum_vec(m[target]));
    }

    // 3d. In-place m[k] += 1 on unique HashMap<i64, i64> (0 heap allocs).
    {
        var m = make_map(n);
        let _warm = m.get(0);
        let b = snap_before();
        for step in 0..16 {
            let k = (step * (n / 16)) % n;
            m[k] += 1;
        }
        let a = snap_after();
        var sum = 0;
        for step in 0..16 {
            let k = (step * (n / 16)) % n;
            sum += m[k];
        }
        report("map_add_assign", b, a, sum);
    }

    // 3e. In-place grid[i][j] = x on unique Vec<Vec<i64>> (0 heap allocs).
    {
        var grid: Vec<Vec<i64>> = Vec.new();
        for row in 0..n {
            if row == n / 2 {
                grid.push(make_vec(n));
            } else {
                grid.push([row, row + 1]);
            }
        }
        let target_row = n / 2;
        let b = snap_before();
        for step in 0..16 {
            let col = (step * (n / 16)) % n;
            grid[target_row][col] = col * 10 + 7;
        }
        let a = snap_after();
        var sum = 0;
        for step in 0..16 {
            let col = (step * (n / 16)) % n;
            sum += grid[target_row][col];
        }
        report("grid_store", b, a, sum);
    }

    // 3f. Amortized O(1) growth: N vs 4N consecutive inserts into unique HashSet<i64>
    // across multiple rehash boundaries.
    {
        var set: HashSet<i64> = HashSet.new();
        let b = snap_before();
        for i in 0..n {
            set.insert(i);
        }
        let a = snap_after();
        var sum = 0;
        for x in set {
            sum += x;
        }
        report("set_insert_growth", b, a, sum + set.len());
    }
}
"#;

const ROW4_BODY: &str = r#"
fn main() {
    let n = parse_n();

    // 4a. Shared Vec<i64>
    {
        var v = make_vec(n);
        let snap = v;

        let b1 = snap_before();
        v.push(n);
        let a1 = snap_after();
        report("vec_first", b1, a1, sum_vec(v) * 1000 + sum_vec(snap));

        let b2 = snap_before();
        v.push(n + 1);
        let a2 = snap_after();
        report("vec_second", b2, a2, sum_vec(v) * 1000 + sum_vec(snap));
    }

    // 4b. Shared HashMap<i64, i64>
    {
        var m = make_map(n);
        let snap = m;

        let b1 = snap_before();
        m.insert(n, n * 10);
        let a1 = snap_after();
        report(
            "map_first",
            b1,
            a1,
            sum_map_values(m) * 1000 + sum_map_values(snap),
        );

        let b2 = snap_before();
        m.insert(n + 1, (n + 1) * 10);
        let a2 = snap_after();
        report(
            "map_second",
            b2,
            a2,
            sum_map_values(m) * 1000 + sum_map_values(snap),
        );
    }

    // 4c. Shared N x N nested Vec<Vec<i64>> (N^2 total elements: 4,096 vs 65,536).
    // Outer push must copy only N outer slots and retain the N inner vectors
    // without recursively copying inner elements.
    {
        var grid: Vec<Vec<i64>> = Vec.new();
        for i in 0..n {
            var row: Vec<i64> = Vec.new();
            for j in 0..n {
                row.push(i + j);
            }
            grid.push(row);
        }
        let extra1: Vec<i64> = [1, 2, 3];
        let extra2: Vec<i64> = [4, 5, 6];
        let snap = grid;

        let b1 = snap_before();
        grid.push(extra1);
        let a1 = snap_after();
        let chk1 = grid.len() * 100000
            + snap.len() * 1000
            + sum_vec(grid[0])
            + sum_vec(snap[n - 1])
            + sum_vec(grid[n]);
        report("nested_outer_first", b1, a1, chk1);

        let b2 = snap_before();
        grid.push(extra2);
        let a2 = snap_after();
        let chk2 = grid.len() * 100000
            + snap.len() * 1000
            + sum_vec(grid[0])
            + sum_vec(snap[n - 1])
            + sum_vec(grid[n + 1]);
        report("nested_outer_second", b2, a2, chk2);
    }

    // 4d. Shared nested Vec<Vec<i64>> — inner push detaches outer (N slots) and
    // inner (N elements) levels once, then subsequent inner push is unique.
    {
        var grid: Vec<Vec<i64>> = Vec.new();
        for row in 0..n {
            if row == 0 {
                grid.push(make_vec(n));
            } else {
                grid.push([row, row + 1]);
            }
        }
        let snap = grid;

        let b1 = snap_before();
        grid[0].push(999);
        let a1 = snap_after();
        report(
            "nested_inner_first",
            b1,
            a1,
            sum_vec(grid[0]) * 1000 + sum_vec(snap[0]),
        );

        let b2 = snap_before();
        grid[0].push(1000);
        let a2 = snap_after();
        report(
            "nested_inner_second",
            b2,
            a2,
            sum_vec(grid[0]) * 1000 + sum_vec(snap[0]),
        );
    }
}
"#;

const ROW5_BODY: &str = r#"
fn string_checksum(s: string) -> i64 {
    var count = 0;
    var marks = 0;
    for ch in s {
        count += 1;
        if ch == 'a' || ch == '0' {
            marks += 1;
        }
    }
    count * 10000 + marks
}

fn main() {
    let n = parse_n();
    let chunk4 = "abcd";
    let chunk16 = "0123456789abcdef";

    // 5a. s = s + t (4-byte suffix)
    {
        var s = "";
        let b = snap_before();
        for _ in 0..n {
            s = s + chunk4;
        }
        let a = snap_after();
        report("str_concat_4", b, a, string_checksum(s));
    }

    // 5b. s += t (4-byte suffix)
    {
        var s = "";
        let b = snap_before();
        for _ in 0..n {
            s += chunk4;
        }
        let a = snap_after();
        report("str_add_assign_4", b, a, string_checksum(s));
    }

    // 5c. s = s + t (16-byte suffix = 4x wider to verify O(len(t)) scaling)
    {
        var s = "";
        let b = snap_before();
        for _ in 0..n {
            s = s + chunk16;
        }
        let a = snap_after();
        report("str_concat_16", b, a, string_checksum(s));
    }

    // 5d. s += t (16-byte suffix)
    {
        var s = "";
        let b = snap_before();
        for _ in 0..n {
            s += chunk16;
        }
        let a = snap_after();
        report("str_add_assign_16", b, a, string_checksum(s));
    }
}
"#;

const ROW6_BODY: &str = r#"
actor Inspector {
    var calls: i64;

    receive fn check_vec(v: Vec<i64>) -> i64 {
        calls += 1;
        let len = v.len();
        let last = len - 1;
        len + v[0] + v[last]
    }

    receive fn check_map(m: HashMap<i64, i64>) -> i64 {
        calls += 1;
        let len = m.len();
        let last = len - 1;
        len + m[0] + m[last]
    }

    receive fn check_str(s: string) -> i64 {
        calls += 1;
        s.len()
    }
}

actor Driver {
    receive fn run(inspector: Inspector, n: i64, rounds: i64) {
        for _ in 0..rounds {
            // 6a. Vec<i64> still used by sender
            {
                let v = make_vec(n);
                let b = snap_before();
                let reply = inspector.check_vec(v).expect("check_vec");
                let a = snap_after();
                let still_used = v.len() + v[n - 1];
                report("send_used_vec", b, a, reply + still_used);
            }

            // 6b. HashMap<i64, i64> still used by sender
            {
                let m = make_map(n);
                let b = snap_before();
                let reply = inspector.check_map(m).expect("check_map");
                let a = snap_after();
                let still_used = m.len() + m[n - 1];
                report("send_used_map", b, a, reply + still_used);
            }

            // 6c. string still used by sender
            {
                let s = make_str(n);
                let b = snap_before();
                let reply = inspector.check_str(s).expect("check_str");
                let a = snap_after();
                let still_used = s.len();
                report("send_used_str", b, a, reply + still_used);
            }
        }
    }
}

fn main() {
    let n = parse_n();
    let inspector = spawn Inspector { calls: 0 };
    let driver = spawn Driver;
    driver.run(inspector, n, parse_rounds()).expect("run");
}
"#;

const ROW7_BODY: &str = r#"
actor Mutator {
    var calls: i64;

    receive fn mutate_vec(v: Vec<i64>) -> i64 {
        calls += 1;
        var local = v;
        local.push(999);
        let len = local.len();
        let last = len - 1;
        len + local[last]
    }

    receive fn mutate_map(m: HashMap<i64, i64>) -> i64 {
        calls += 1;
        var local = m;
        local.insert(999999, 42);
        local.len() + local[999999]
    }

    receive fn mutate_str(s: string) -> i64 {
        calls += 1;
        var local = s;
        local = local + "!";
        local.len()
    }
}

actor Driver {
    receive fn run(mutator: Mutator, n: i64, rounds: i64) {
        for _ in 0..rounds {
            // 7a. Last-use Vec<i64> transferred and mutated inside actor
            {
                let v = make_vec(n);
                let b = snap_before();
                let reply = mutator.mutate_vec(v).expect("mutate_vec");
                let a = snap_after();
                report("last_use_vec", b, a, reply);
            }

            // 7b. Last-use HashMap<i64, i64> transferred and mutated inside actor
            {
                let m = make_map(n);
                let b = snap_before();
                let reply = mutator.mutate_map(m).expect("mutate_map");
                let a = snap_after();
                report("last_use_map", b, a, reply);
            }

            // 7c. Last-use string transferred and appended inside actor.
            // Build a string of length `n - 1` (63 / 255) so its doubling buffer has
            // spare capacity; unique transfer appends in place (1 byte copied), while
            // a spurious retain would detach and copy all `n` bytes.
            {
                let s = make_str(n - 1);
                let b = snap_before();
                let reply = mutator.mutate_str(s).expect("mutate_str");
                let a = snap_after();
                report("last_use_str", b, a, reply);
            }

            // 7d-f. Negative controls: sending to the exact same mutating handlers
            // while the sender keeps a live reference MUST detach inside the actor.
            {
                let v = make_vec(n);
                let b = snap_before();
                let reply = mutator.mutate_vec(v).expect("mutate_vec shared");
                let a = snap_after();
                report("shared_ctrl_vec", b, a, reply + v.len());
            }
            {
                let m = make_map(n);
                let b = snap_before();
                let reply = mutator.mutate_map(m).expect("mutate_map shared");
                let a = snap_after();
                report("shared_ctrl_map", b, a, reply + m.len());
            }
            {
                let s = make_str(n - 1);
                let b = snap_before();
                let reply = mutator.mutate_str(s).expect("mutate_str shared");
                let a = snap_after();
                report("shared_ctrl_str", b, a, reply + s.len());
            }
        }
    }
}

fn main() {
    let n = parse_n();
    let mutator = spawn Mutator { calls: 0 };
    let driver = spawn Driver;
    driver.run(mutator, n, parse_rounds()).expect("run");
}
"#;

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
struct CaseMetrics {
    detaches: i64,
    retains: i64,
    copied_elements: i64,
    copied_bytes: i64,
    traversed_slots: i64,
    string_copied_bytes: i64,
    allocs: i64,
    checksum: i64,
}

fn compile_o2(name: &str, body: &str) -> (tempfile::TempDir, PathBuf) {
    require_codegen();
    let dir = support::tempdir();
    let src_path = dir.path().join(format!("{name}.hew"));
    let bin_path = hew_testutil::compiled_binary_path(dir.path(), name);
    let full_source = format!("{OBSERVE_PREAMBLE}\n{body}");
    std::fs::write(&src_path, full_source).expect("write Hew cost-model fixture");

    let mut build = hew_command();
    build
        .args(["build", "--opt-level", "2", "-o"])
        .arg(&bin_path)
        .arg(&src_path)
        .current_dir(dir.path());
    let output = run_bounded_command(build, format!("hew build --opt-level 2 {name}.hew"));
    assert_success(&output, &format!("compile {name}.hew at O2"));
    (dir, bin_path)
}

/// Run every case `rounds` times at `size`. The structural counters and the
/// checksum must agree in every round; the allocation count is the smallest.
fn run_at_size(
    bin_path: &Path,
    label: &str,
    size: i64,
    rounds: usize,
) -> BTreeMap<String, CaseMetrics> {
    let mut cmd = Command::new(bin_path);
    cmd.args([size.to_string(), rounds.to_string()])
        .env("HEW_OBSERVE", "1")
        .env("HEW_WORKERS", "1")
        .env_remove("HEW_DETERMINISTIC");
    let output = run_bounded_command(cmd, format!("run {label} N={size}"));
    assert_success(&output, &format!("run {label} at N={size}"));

    let stdout = String::from_utf8(output.stdout).expect("UTF-8 stdout");
    let mut samples = BTreeMap::<String, Vec<CaseMetrics>>::new();
    for line in stdout.lines() {
        let Some(rest) = line.strip_prefix("CASE ") else {
            continue;
        };
        let mut parts = rest.split_whitespace();
        let case_name = parts.next().expect("case label").to_owned();
        let mut fields = BTreeMap::new();
        for token in parts {
            let (key, val) = token
                .split_once('=')
                .unwrap_or_else(|| panic!("malformed metric token `{token}` in `{line}`"));
            let parsed: i64 = val
                .parse()
                .unwrap_or_else(|e| panic!("invalid integer `{val}` for `{key}`: {e}"));
            fields.insert(key, parsed);
        }
        let metrics = CaseMetrics {
            detaches: fields["detaches"],
            retains: fields["retains"],
            copied_elements: fields["copied_elements"],
            copied_bytes: fields["copied_bytes"],
            traversed_slots: fields["traversed_slots"],
            string_copied_bytes: fields["string_copied_bytes"],
            allocs: fields["allocs"],
            checksum: fields["checksum"],
        };
        samples.entry(case_name).or_default().push(metrics);
    }
    assert!(
        !samples.is_empty(),
        "no CASE lines emitted for {label} at N={size}; stdout:\n{stdout}"
    );
    samples
        .into_iter()
        .map(|(case, samples)| {
            assert_eq!(
                samples.len(),
                rounds,
                "{case} must report once a round; stdout:\n{stdout}"
            );
            let allocs = samples.iter().map(|sample| sample.allocs).min().unwrap();
            let least = CaseMetrics {
                allocs,
                ..samples[0]
            };
            for sample in samples {
                assert_eq!(
                    CaseMetrics { allocs, ..sample },
                    least,
                    "{case} structural costs differ between rounds; stdout:\n{stdout}"
                );
            }
            (case, least)
        })
        .collect()
}

fn run_pair(
    name: &str,
    body: &str,
    rounds: usize,
) -> (BTreeMap<String, CaseMetrics>, BTreeMap<String, CaseMetrics>) {
    let (_dir, bin) = compile_o2(name, body);
    let small = run_at_size(&bin, name, SMALL_N, rounds);
    let large = run_at_size(&bin, name, LARGE_N, rounds);
    if std::env::var_os("HEW_COST_MODEL_DUMP").is_some() {
        for (case, small_m) in &small {
            let large_m = &large[case];
            eprintln!("[{name}/{case}] N={SMALL_N}: {small_m:?}");
            eprintln!("[{name}/{case}] 4N={LARGE_N}: {large_m:?}");
        }
    }
    (small, large)
}

fn assert_zero_detach_copy_and_traversal(context: &str, metrics: CaseMetrics) {
    assert_eq!(metrics.detaches, 0, "{context} detaches: {metrics:?}");
    assert_eq!(
        metrics.copied_elements, 0,
        "{context} copied_elements: {metrics:?}"
    );
    assert_eq!(
        metrics.copied_bytes, 0,
        "{context} copied_bytes: {metrics:?}"
    );
    assert_eq!(
        metrics.traversed_slots, 0,
        "{context} traversed_slots: {metrics:?}"
    );
    assert_eq!(
        metrics.string_copied_bytes, 0,
        "{context} string_copied_bytes: {metrics:?}"
    );
}

fn assert_actor_allocs_o1(context: &str, small: CaseMetrics, large: CaseMetrics) {
    assert_eq!(
        small.allocs, large.allocs,
        "{context} heap allocs must not depend on N (N={small:?}, 4N={large:?})"
    );
}

fn assert_shared_second_write_unique(
    label: &str,
    small: CaseMetrics,
    large: CaseMetrics,
    expected_small: i64,
    expected_large: i64,
    require_zero_allocs: bool,
) {
    assert_eq!(small.checksum, expected_small, "row4/{label}/N checksum");
    assert_eq!(large.checksum, expected_large, "row4/{label}/4N checksum");
    assert_eq!(
        small.allocs, large.allocs,
        "row4/{label} second-write allocs must be O(1) (N={small:?}, 4N={large:?})"
    );
    for (tag, metrics) in [("N", small), ("4N", large)] {
        assert_zero_detach_copy_and_traversal(&format!("row4/{label}/{tag}"), metrics);
        assert_eq!(
            metrics.retains, 0,
            "row4/{label}/{tag} retains: {metrics:?}"
        );
        if require_zero_allocs {
            assert_eq!(metrics.allocs, 0, "row4/{label}/{tag} allocs: {metrics:?}");
        }
    }
}

fn sum_0_to(n: i64) -> i64 {
    n * (n - 1) / 2
}

fn sum_map_vals(n: i64) -> i64 {
    3 * sum_0_to(n) + n
}

/// Row 1: Bind, pass, return, capture, and `for`-iterate non-resource values
/// (`Vec<i64>`, `HashMap<i64, i64>`, `HashSet<i64>`, `string`, nested record
/// holding `Vec`): 0 detaches, 0 copied elements, O(1) retains identical at N and 4N.
#[test]
fn row1_bind_pass_return_capture_and_for_iterate_are_o1() {
    let (small_map, large_map) = run_pair("cost_row1", ROW1_BODY, 1);

    // Part A: bind, pass, return, capture — strictly 0 detaches, 0 copies, 0 slot traversals.
    for (label, expected_small, expected_large, expects_collection_retains) in [
        (
            "vec_ops",
            2 * (SMALL_N - 1) + 3 * SMALL_N,
            2 * (LARGE_N - 1) + 3 * LARGE_N,
            true,
        ),
        ("map_ops", 5 * SMALL_N, 5 * LARGE_N, true),
        ("set_ops", 5 * SMALL_N, 5 * LARGE_N, true),
        ("string_ops", 5 * SMALL_N, 5 * LARGE_N, false),
        (
            "bundle_ops",
            2 * (7 + SMALL_N) + 3 * SMALL_N,
            2 * (7 + LARGE_N) + 3 * LARGE_N,
            true,
        ),
    ] {
        let small = small_map[label];
        let large = large_map[label];
        assert_eq!(small.checksum, expected_small, "row1/{label} N checksum");
        assert_eq!(large.checksum, expected_large, "row1/{label} 4N checksum");
        assert_zero_detach_copy_and_traversal(&format!("row1/{label}/N"), small);
        assert_zero_detach_copy_and_traversal(&format!("row1/{label}/4N"), large);
        assert_eq!(
            small.retains, large.retains,
            "row1/{label} retains must be O(1) independent of N (N={small:?}, 4N={large:?})"
        );
        assert_eq!(
            small.allocs, large.allocs,
            "row1/{label} heap allocs must be O(1) independent of N (N={small:?}, 4N={large:?})"
        );
        if expects_collection_retains {
            assert!(
                small.retains > 0,
                "row1/{label} must exercise real backing retains (N={small:?})"
            );
        }
    }

    // Part B: `for`-iteration — 0 detaches, 0 copies, O(1) retains, single-pass traversal.
    for (label, expected_small, expected_large, has_hash_slots) in [
        ("vec_iter", sum_0_to(SMALL_N), sum_0_to(LARGE_N), false),
        (
            "map_iter",
            sum_0_to(SMALL_N) + sum_map_vals(SMALL_N),
            sum_0_to(LARGE_N) + sum_map_vals(LARGE_N),
            true,
        ),
        ("set_iter", sum_0_to(SMALL_N), sum_0_to(LARGE_N), true),
        ("string_iter", SMALL_N, LARGE_N, false),
        ("bundle_iter", sum_0_to(SMALL_N), sum_0_to(LARGE_N), false),
    ] {
        let small = small_map[label];
        let large = large_map[label];
        assert_eq!(small.checksum, expected_small, "row1/{label} N checksum");
        assert_eq!(large.checksum, expected_large, "row1/{label} 4N checksum");
        assert_eq!(small.retains, large.retains, "row1/{label} O(1) retains");
        assert_eq!(small.allocs, large.allocs, "row1/{label} O(1) allocs");
        if has_hash_slots {
            for (tag, m) in [("N", small), ("4N", large)] {
                assert_eq!(m.detaches, 0, "row1/{label}/{tag} detaches: {m:?}");
                assert_eq!(m.copied_elements, 0, "row1/{label}/{tag} copies: {m:?}");
                assert_eq!(m.copied_bytes, 0, "row1/{label}/{tag} bytes: {m:?}");
                assert_eq!(m.string_copied_bytes, 0, "row1/{label}/{tag} str: {m:?}");
            }
            // Single pass over the hash table: at most 2 * N slots (load factor >= 0.5),
            // scaling linearly 4x from N to 4N (catching double-traversal regressions).
            assert!(
                small.traversed_slots >= SMALL_N && small.traversed_slots <= 2 * SMALL_N,
                "row1/{label} N single-pass slot bound exceeded: {small:?}"
            );
            assert_eq!(
                large.traversed_slots,
                4 * small.traversed_slots,
                "row1/{label} slot traversal must scale linearly (N={small:?}, 4N={large:?})"
            );
        } else {
            assert_zero_detach_copy_and_traversal(&format!("row1/{label}/N"), small);
            assert_zero_detach_copy_and_traversal(&format!("row1/{label}/4N"), large);
        }
    }
}

/// Row 2: Read element, index, `len`, `contains`:
/// 0 detaches, 0 retains, 0 copied elements, 0 slot traversals, 0 heap allocs at both N and 4N.
#[test]
fn row2_read_index_len_contains_have_zero_cost() {
    let (small_map, large_map) = run_pair("cost_row2", ROW2_BODY, 1);

    let expected = |size: i64| -> i64 {
        let mut acc = 0;
        for step in 0..16 {
            let idx = (step * (size / 16)) % size;
            acc += idx; // v[idx]
            acc += size; // v.len()
            acc += idx * 3 + 1; // m[idx]
            acc += idx * 3 + 1; // m.get(idx)
            acc += size; // m.len()
            acc += size; // s.len()
            acc += 1; // s.get(idx)
            acc += 1; // set.contains(idx)
            acc += 1; // !set.contains(size + step + 1)
            acc += size; // set.len()
        }
        acc
    };

    for (tag, metrics, size) in [
        ("N", small_map["reads"], SMALL_N),
        ("4N", large_map["reads"], LARGE_N),
    ] {
        assert_eq!(metrics.checksum, expected(size), "row2/{tag} checksum");
        assert_zero_detach_copy_and_traversal(&format!("row2/{tag}"), metrics);
        assert_eq!(metrics.retains, 0, "row2/{tag} retains: {metrics:?}");
        assert_eq!(metrics.allocs, 0, "row2/{tag} heap allocs: {metrics:?}");
    }
}

/// Row 3: Unique-buffer write through `var` place (`v.push(x)`, `m[k].push(x)`,
/// `m[k] += 1`, `grid[i][j] = x`, `set.insert(x)`): 0 detaches, 0 retains, 0
/// copied elements, 0 slot traversals; logarithmic growth across N vs 4N
/// consecutive pushes; 0 heap allocs for in-place `m[k] += 1`, `grid[i][j] = x`
/// and spare-capacity `v.push(x)`.
#[test]
fn row3_unique_var_place_writes_do_not_detach() {
    let (small_map, large_map) = run_pair("cost_row3", ROW3_BODY, 1);

    let expected_map_add = |size: i64| -> i64 {
        let mut sum = 0;
        for step in 0..16 {
            let k = (step * (size / 16)) % size;
            sum += (k * 3 + 1) + 1;
        }
        sum
    };
    let expected_grid = |size: i64| -> i64 {
        let mut sum = 0;
        for step in 0..16 {
            let col = (step * (size / 16)) % size;
            sum += col * 10 + 7;
        }
        sum
    };

    // Zero-allocation in-place / spare-capacity writes.
    for (label, expected_small, expected_large) in [
        ("vec_push_spare", sum_0_to(SMALL_N), sum_0_to(LARGE_N)),
        (
            "map_add_assign",
            expected_map_add(SMALL_N),
            expected_map_add(LARGE_N),
        ),
        ("grid_store", expected_grid(SMALL_N), expected_grid(LARGE_N)),
    ] {
        for (tag, metrics, expected) in [
            ("N", small_map[label], expected_small),
            ("4N", large_map[label], expected_large),
        ] {
            assert_eq!(metrics.checksum, expected, "row3/{label}/{tag} checksum");
            assert_zero_detach_copy_and_traversal(&format!("row3/{label}/{tag}"), metrics);
            assert_eq!(
                metrics.retains, 0,
                "row3/{label}/{tag} retains: {metrics:?}"
            );
            assert_eq!(
                metrics.allocs, 0,
                "row3/{label}/{tag} must perform 0 heap allocs: {metrics:?}"
            );
        }
    }

    // Amortized O(1) growth across N vs 4N consecutive pushes (crossing multiple doublings).
    for label in ["vec_push_growth", "map_vec_push_growth"] {
        let small = small_map[label];
        let large = large_map[label];
        assert_eq!(small.checksum, sum_0_to(SMALL_N), "row3/{label} N checksum");
        assert_eq!(
            large.checksum,
            sum_0_to(LARGE_N),
            "row3/{label} 4N checksum"
        );
        for (tag, metrics) in [("N", small), ("4N", large)] {
            assert_zero_detach_copy_and_traversal(&format!("row3/{label}/{tag}"), metrics);
            assert_eq!(
                metrics.retains, 0,
                "row3/{label}/{tag} retains: {metrics:?}"
            );
        }
        // Geometric capacity doubling adds at most +4 reallocations for 4x size (O(log N),
        // catching O(N) realloc-per-push regressions).
        assert!(
            small.allocs <= 10 && large.allocs <= small.allocs + 4,
            "row3/{label} allocs must grow logarithmically across N vs 4N (N={small:?}, 4N={large:?})"
        );
    }

    // Amortized O(1) growth across N vs 4N HashSet inserts crossing rehash boundaries.
    let set_small = small_map["set_insert_growth"];
    let set_large = large_map["set_insert_growth"];
    assert_eq!(
        set_small.checksum,
        sum_0_to(SMALL_N) + SMALL_N,
        "row3/set_insert_growth N checksum"
    );
    assert_eq!(
        set_large.checksum,
        sum_0_to(LARGE_N) + LARGE_N,
        "row3/set_insert_growth 4N checksum"
    );
    for (tag, metrics) in [("N", set_small), ("4N", set_large)] {
        assert_zero_detach_copy_and_traversal(&format!("row3/set_insert_growth/{tag}"), metrics);
        assert_eq!(
            metrics.retains, 0,
            "row3/set_insert_growth/{tag} retains: {metrics:?}"
        );
    }
    assert!(
        set_large.allocs <= 4 * set_small.allocs + 8,
        "row3/set_insert_growth allocs grew faster than linearly (N={set_small:?}, 4N={set_large:?})"
    );
}

struct Row4Spec {
    first_label: &'static str,
    second_label: &'static str,
    expected_detaches: i64,
    copied_mult: i64,
    elem_width: i64,
    retain_mult: i64,
    first_chk_small: i64,
    first_chk_large: i64,
    second_chk_small: i64,
    second_chk_large: i64,
    second_zero_allocs: bool,
}

fn assert_row4_case(
    small_map: &BTreeMap<String, CaseMetrics>,
    large_map: &BTreeMap<String, CaseMetrics>,
    spec: &Row4Spec,
) {
    let first = spec.first_label;
    let small = small_map[first];
    let large = large_map[first];
    assert_eq!(small.checksum, spec.first_chk_small, "row4/{first} N chk");
    assert_eq!(large.checksum, spec.first_chk_large, "row4/{first} 4N chk");
    assert_eq!(
        small.detaches, spec.expected_detaches,
        "row4/{first} N: {small:?}"
    );
    assert_eq!(
        large.detaches, spec.expected_detaches,
        "row4/{first} 4N: {large:?}"
    );
    assert_eq!(
        small.copied_elements,
        spec.copied_mult * SMALL_N,
        "row4/{first} N copied_elements: {small:?}"
    );
    assert_eq!(
        large.copied_elements,
        spec.copied_mult * LARGE_N,
        "row4/{first} 4N copied_elements: {large:?}"
    );
    assert_eq!(
        small.copied_bytes,
        spec.copied_mult * SMALL_N * spec.elem_width,
        "row4/{first} N copied_bytes: {small:?}"
    );
    assert_eq!(
        large.copied_bytes,
        spec.copied_mult * LARGE_N * spec.elem_width,
        "row4/{first} 4N copied_bytes: {large:?}"
    );
    assert_eq!(
        small.retains,
        spec.retain_mult * SMALL_N,
        "row4/{first} N retains: {small:?}"
    );
    assert_eq!(
        large.retains,
        spec.retain_mult * LARGE_N,
        "row4/{first} 4N retains: {large:?}"
    );
    assert!(
        small.traversed_slots >= spec.copied_mult * SMALL_N,
        "row4/{first} N traversed_slots: {small:?}"
    );
    assert_eq!(
        large.traversed_slots,
        4 * small.traversed_slots,
        "row4/{first} traversed_slots must scale linearly (N={small:?}, 4N={large:?})"
    );
    assert_shared_second_write_unique(
        spec.second_label,
        small_map[spec.second_label],
        large_map[spec.second_label],
        spec.second_chk_small,
        spec.second_chk_large,
        spec.second_zero_allocs,
    );
}

/// Row 4: First write through shared buffer, then later writes unique
/// (`Vec<i64>`, `HashMap<i64, i64>`, `N x N` nested `Vec<Vec<i64>>`):
/// 1 detach per shared level, exact `copied_elements` and `copied_bytes` scaling
/// 4x from N to 4N, outer push on an `N x N` `Vec<Vec<i64>>` copies N outer
/// slots and retains N inner vectors without copying inner elements, content
/// checksums validate both mutated and preserved snapshots, and second writes
/// perform 0 detaches, 0 retains, 0 copies, and 0 traversals.
#[test]
fn row4_shared_first_write_detaches_linearly_then_unique() {
    let (small_map, large_map) = run_pair("cost_row4", ROW4_BODY, 1);

    let vec_chk = |n: i64, extra: i64| (sum_0_to(n) + extra) * 1000 + sum_0_to(n);
    let map_chk = |n: i64, extra: i64| (sum_map_vals(n) + extra) * 1000 + sum_map_vals(n);
    let nested_outer_chk = |n: i64, added_rows: i64, tail_sum: i64| {
        let row0_sum = sum_0_to(n);
        let last_snap_row_sum = n * (n - 1) + sum_0_to(n);
        (n + added_rows) * 100_000 + n * 1000 + row0_sum + last_snap_row_sum + tail_sum
    };

    let specs = [
        Row4Spec {
            first_label: "vec_first",
            second_label: "vec_second",
            expected_detaches: 1,
            copied_mult: 1,
            elem_width: 8,
            retain_mult: 0,
            first_chk_small: vec_chk(SMALL_N, SMALL_N),
            first_chk_large: vec_chk(LARGE_N, LARGE_N),
            second_chk_small: vec_chk(SMALL_N, 2 * SMALL_N + 1),
            second_chk_large: vec_chk(LARGE_N, 2 * LARGE_N + 1),
            second_zero_allocs: true,
        },
        Row4Spec {
            first_label: "map_first",
            second_label: "map_second",
            expected_detaches: 1,
            copied_mult: 1,
            elem_width: 16,
            retain_mult: 0,
            first_chk_small: map_chk(SMALL_N, SMALL_N * 10),
            first_chk_large: map_chk(LARGE_N, LARGE_N * 10),
            second_chk_small: map_chk(SMALL_N, (2 * SMALL_N + 1) * 10),
            second_chk_large: map_chk(LARGE_N, (2 * LARGE_N + 1) * 10),
            second_zero_allocs: false,
        },
        Row4Spec {
            first_label: "nested_outer_first",
            second_label: "nested_outer_second",
            expected_detaches: 1,
            copied_mult: 1,
            elem_width: 8,
            retain_mult: 1,
            first_chk_small: nested_outer_chk(SMALL_N, 1, 6),
            first_chk_large: nested_outer_chk(LARGE_N, 1, 6),
            second_chk_small: nested_outer_chk(SMALL_N, 2, 15),
            second_chk_large: nested_outer_chk(LARGE_N, 2, 15),
            second_zero_allocs: true,
        },
        Row4Spec {
            first_label: "nested_inner_first",
            second_label: "nested_inner_second",
            expected_detaches: 2,
            copied_mult: 2,
            elem_width: 8,
            retain_mult: 1,
            first_chk_small: vec_chk(SMALL_N, 999),
            first_chk_large: vec_chk(LARGE_N, 999),
            second_chk_small: vec_chk(SMALL_N, 1999),
            second_chk_large: vec_chk(LARGE_N, 1999),
            second_zero_allocs: true,
        },
    ];
    for spec in &specs {
        assert_row4_case(&small_map, &large_map, spec);
    }
}

/// Row 5: `s = s + t` AND `s += t` when the old `s` is unused:
/// `string.copied_bytes_total` is amortized O(len(t)) across both N vs 4N
/// appends and 4-byte vs 16-byte suffixes (linear ~4x, NOT quadratic ~16x).
#[test]
fn row5_string_append_is_amortized_linear_not_quadratic() {
    let (small_map, large_map) = run_pair("cost_row5", ROW5_BODY, 1);

    for (label, chunk_len, marks_per_chunk) in [
        ("str_concat_4", 4_i64, 1_i64),
        ("str_add_assign_4", 4_i64, 1_i64),
        ("str_concat_16", 16_i64, 2_i64),
        ("str_add_assign_16", 16_i64, 2_i64),
    ] {
        let small = small_map[label];
        let large = large_map[label];
        assert_eq!(
            small.checksum,
            (SMALL_N * chunk_len) * 10_000 + SMALL_N * marks_per_chunk,
            "row5/{label} N content checksum"
        );
        assert_eq!(
            large.checksum,
            (LARGE_N * chunk_len) * 10_000 + LARGE_N * marks_per_chunk,
            "row5/{label} 4N content checksum"
        );
        for (tag, metrics) in [("N", small), ("4N", large)] {
            assert_eq!(
                metrics.detaches, 0,
                "row5/{label}/{tag} detaches: {metrics:?}"
            );
            assert_eq!(
                metrics.retains, 0,
                "row5/{label}/{tag} retains: {metrics:?}"
            );
            assert_eq!(
                metrics.copied_elements, 0,
                "row5/{label}/{tag} copied_elements: {metrics:?}"
            );
            assert_eq!(
                metrics.copied_bytes, 0,
                "row5/{label}/{tag} copied_bytes: {metrics:?}"
            );
            assert_eq!(
                metrics.traversed_slots, 0,
                "row5/{label}/{tag} traversed_slots: {metrics:?}"
            );
        }
        // Doubling growth adds O(log N) allocations (at most +4 for 4x size), not O(N).
        assert!(
            large.allocs <= small.allocs + 4,
            "row5/{label} allocs grew faster than O(log N): N={}, 4N={}",
            small.allocs,
            large.allocs
        );
        // Every appended byte is copied at least once, and amortized doubling
        // keeps total copied bytes <= 3 * total_len (quadratic would be ~33x at N=64, ~129x at 4N=256).
        assert!(
            small.string_copied_bytes >= SMALL_N * chunk_len
                && small.string_copied_bytes <= 3 * SMALL_N * chunk_len,
            "row5/{label} N string_copied_bytes out of linear amortized range: {small:?}"
        );
        assert!(
            large.string_copied_bytes >= LARGE_N * chunk_len
                && large.string_copied_bytes <= 3 * LARGE_N * chunk_len,
            "row5/{label} 4N string_copied_bytes out of linear amortized range: {large:?}"
        );
        assert!(
            large.string_copied_bytes <= 5 * small.string_copied_bytes,
            "row5/{label} scaled faster than linearly with N: N={}, 4N={}",
            small.string_copied_bytes,
            large.string_copied_bytes
        );
    }

    // Scaling suffix length 4x (4 -> 16 bytes) must also stay linear (~4x), not quadratic (~16x).
    for (narrow, wide) in [
        ("str_concat_4", "str_concat_16"),
        ("str_add_assign_4", "str_add_assign_16"),
    ] {
        for (tag, map) in [("N", &small_map), ("4N", &large_map)] {
            let narrow_bytes = map[narrow].string_copied_bytes;
            let wide_bytes = map[wide].string_copied_bytes;
            assert!(
                wide_bytes <= 5 * narrow_bytes,
                "row5/{tag} {narrow}->{wide} scaled faster than linearly in len(t): {narrow_bytes} -> {wide_bytes}"
            );
        }
    }
}

/// Row 6: Send a value the sender still uses to an actor (`Vec<i64>`,
/// `HashMap<i64, i64>`, `string`): 0 detaches, 0 copied elements, 0 slot
/// traversals, and exact O(1) retain (`1` per collection buffer) at N and 4N.
#[test]
fn row6_actor_send_while_sender_still_uses_is_o1_retain() {
    let (small_map, large_map) = run_pair("cost_row6", ROW6_BODY, ACTOR_SEND_ROUNDS);

    for (label, expected_small, expected_large, expected_retains) in [
        (
            "send_used_vec",
            2 * (SMALL_N + (SMALL_N - 1)),
            2 * (LARGE_N + (LARGE_N - 1)),
            1,
        ),
        (
            "send_used_map",
            (SMALL_N + 1 + ((SMALL_N - 1) * 3 + 1)) + (SMALL_N + ((SMALL_N - 1) * 3 + 1)),
            (LARGE_N + 1 + ((LARGE_N - 1) * 3 + 1)) + (LARGE_N + ((LARGE_N - 1) * 3 + 1)),
            1,
        ),
        ("send_used_str", 2 * SMALL_N, 2 * LARGE_N, 0),
    ] {
        let small = small_map[label];
        let large = large_map[label];
        assert_eq!(small.checksum, expected_small, "row6/{label} N checksum");
        assert_eq!(large.checksum, expected_large, "row6/{label} 4N checksum");
        assert_zero_detach_copy_and_traversal(&format!("row6/{label}/N"), small);
        assert_zero_detach_copy_and_traversal(&format!("row6/{label}/4N"), large);
        assert_eq!(
            small.retains, expected_retains,
            "row6/{label} N must perform exact {expected_retains} retain(s): {small:?}"
        );
        assert_eq!(
            large.retains, expected_retains,
            "row6/{label} 4N must perform exact {expected_retains} retain(s): {large:?}"
        );
        assert_actor_allocs_o1(&format!("row6/{label}"), small, large);
    }
}

/// Row 7: Send a value at its last use to an actor (`Vec<i64>`,
/// `HashMap<i64, i64>`, `string`): 0 detaches, 0 retains, 0 copied elements,
/// 0 slot traversals, AND subsequent mutation inside the receiving actor does
/// 0 detaches (proving O(1) unique ownership transfer, not an extra retain).
#[test]
fn row7_actor_send_at_last_use_transfers_uniquely_without_detach() {
    let (small_map, large_map) = run_pair("cost_row7", ROW7_BODY, ACTOR_SEND_ROUNDS);

    for (label, expected_small, expected_large) in [
        ("last_use_vec", (SMALL_N + 1) + 999, (LARGE_N + 1) + 999),
        ("last_use_map", (SMALL_N + 1) + 42, (LARGE_N + 1) + 42),
        ("last_use_str", SMALL_N, LARGE_N),
    ] {
        let small = small_map[label];
        let large = large_map[label];
        assert_eq!(small.checksum, expected_small, "row7/{label} N checksum");
        assert_eq!(large.checksum, expected_large, "row7/{label} 4N checksum");
        for (tag, metrics) in [("N", small), ("4N", large)] {
            assert_eq!(
                metrics.detaches, 0,
                "row7/{label}/{tag} must transfer uniquely with 0 detaches on actor mutation: {metrics:?}"
            );
            assert_eq!(
                metrics.retains, 0,
                "row7/{label}/{tag} must transfer uniquely with 0 retains: {metrics:?}"
            );
            assert_eq!(
                metrics.copied_elements, 0,
                "row7/{label}/{tag} copied_elements: {metrics:?}"
            );
            assert_eq!(
                metrics.copied_bytes, 0,
                "row7/{label}/{tag} copied_bytes: {metrics:?}"
            );
            assert_eq!(
                metrics.traversed_slots, 0,
                "row7/{label}/{tag} traversed_slots: {metrics:?}"
            );
        }
        assert_actor_allocs_o1(&format!("row7/{label}"), small, large);
        if label == "last_use_str" {
            assert_eq!(
                small.string_copied_bytes, 1,
                "row7/last_use_str N must append 1 byte in place without prefix copy: {small:?}"
            );
            assert_eq!(
                large.string_copied_bytes, 1,
                "row7/last_use_str 4N must append 1 byte in place without prefix copy: {large:?}"
            );
        } else {
            assert_eq!(small.string_copied_bytes, 0);
            assert_eq!(large.string_copied_bytes, 0);
        }
    }

    assert_row7_shared_controls(&small_map, &large_map);
    // Each detach allocates its copy, so a counter that reads nothing fails.
    for map in [&small_map, &large_map] {
        for value in ["vec", "map", "str"] {
            let moved = map[&format!("last_use_{value}")];
            let shared = map[&format!("shared_ctrl_{value}")];
            assert!(
                shared.allocs > moved.allocs,
                "row7/{value} detach must show in the allocation count \
                 (moved={moved:?}, shared={shared:?})"
            );
        }
    }
}

fn assert_row7_shared_controls(
    small_map: &BTreeMap<String, CaseMetrics>,
    large_map: &BTreeMap<String, CaseMetrics>,
) {
    // Negative controls: keeping a live sender reference forces the exact same
    // actor handlers to retain once on send and detach linearly in N.
    for (label, expected_small, expected_large, elem_width) in [
        (
            "shared_ctrl_vec",
            (SMALL_N + 1) + 999 + SMALL_N,
            (LARGE_N + 1) + 999 + LARGE_N,
            8_i64,
        ),
        (
            "shared_ctrl_map",
            (SMALL_N + 1) + 42 + SMALL_N,
            (LARGE_N + 1) + 42 + LARGE_N,
            16_i64,
        ),
    ] {
        let small = small_map[label];
        let large = large_map[label];
        assert_eq!(small.checksum, expected_small, "row7/{label} N checksum");
        assert_eq!(large.checksum, expected_large, "row7/{label} 4N checksum");
        assert_eq!(small.retains, 1, "row7/{label} N retain: {small:?}");
        assert_eq!(large.retains, 1, "row7/{label} 4N retain: {large:?}");
        assert_eq!(small.detaches, 1, "row7/{label} N must detach: {small:?}");
        assert_eq!(large.detaches, 1, "row7/{label} 4N must detach: {large:?}");
        assert_eq!(small.copied_elements, SMALL_N, "row7/{label} N: {small:?}");
        assert_eq!(large.copied_elements, LARGE_N, "row7/{label} 4N: {large:?}");
        assert_eq!(
            small.copied_bytes,
            SMALL_N * elem_width,
            "row7/{label} N bytes: {small:?}"
        );
        assert_eq!(
            large.copied_bytes,
            LARGE_N * elem_width,
            "row7/{label} 4N bytes: {large:?}"
        );
    }
    let ctrl_str_small = small_map["shared_ctrl_str"];
    let ctrl_str_large = large_map["shared_ctrl_str"];
    assert_eq!(
        ctrl_str_small.checksum,
        SMALL_N + (SMALL_N - 1),
        "row7/shared_ctrl_str N checksum"
    );
    assert_eq!(
        ctrl_str_large.checksum,
        LARGE_N + (LARGE_N - 1),
        "row7/shared_ctrl_str 4N checksum"
    );
    assert_eq!(
        ctrl_str_small.string_copied_bytes, SMALL_N,
        "row7/shared_ctrl_str N must detach and copy prefix + suffix: {ctrl_str_small:?}"
    );
    assert_eq!(
        ctrl_str_large.string_copied_bytes, LARGE_N,
        "row7/shared_ctrl_str 4N must detach and copy prefix + suffix: {ctrl_str_large:?}"
    );
}
