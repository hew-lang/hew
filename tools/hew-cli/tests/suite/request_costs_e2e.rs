//! Deterministic allocation and copy budgets for request-shaped programs.
//!
//! The corpus in `fixtures/request_costs` holds complete steady-state loops:
//! JSON parse and transform, HTTP routing, a refused flood of header lines,
//! frame relay between actors, a database-shaped query loop, loops that read,
//! move and edit rows, and asks with a deadline or a failing handler. Each test
//! holds one workload to counts per round, where a round is the fixed request
//! mix its fixture documents.
//!
//! The runtime counts come from the difference between a long and a short
//! window, so start-up cost cancels. A driver actor on one worker measures
//! every window inside a single turn, which fixes the order of all other
//! turns. The counters are process-wide, so a runtime thread can still add a
//! block or two to a window; a round's cost is a whole number, and rounding the
//! 64 extra rounds to the nearest one discards anything that does not happen
//! every round.
//!
//! `heap.allocations_total` covers every allocation made through Rust's global
//! allocator, including those inside the JSON and URL helpers.
//! `string.copied_bytes_total` covers concatenation and every append,
//! including the literal and number segments of an f-string. It does not
//! cover slices, splits or text a codec writes. `string.retains_total` counts
//! copies that share a string's text. No runtime counter sees a bytes or
//! handle retain, so the copy and detach sites reported by
//! `hew check --show-costs` are held to a budget too.
//!
//! A change that lowers a count should lower its budget. The tests print every
//! measured count; read them with `--no-capture`.

use crate::support;

use std::collections::BTreeMap;
use std::path::{Path, PathBuf};
use std::process::Command;

use serde_json::Value;
use support::{assert_success, hew_command, require_codegen, run_bounded_command};

/// Extra rounds in the long window of each pair the probe prints.
const EXTRA_ROUNDS: i64 = 64;
const PAIRS: usize = 5;

/// Whether waiting calls run on their own stacks here. Other hosts allocate a
/// resumable frame per wait, which the allocation budgets do not describe.
fn stackful_host() -> bool {
    use std::env::consts::{ARCH, OS};
    hew_mir::physical::stackful_polls(&format!("{ARCH}-{OS}"))
}

/// Upper bounds on what one round may cost.
struct RoundBudget {
    /// On a stackful host.
    allocations: i64,
    string_bytes: i64,
    string_retains: i64,
    slots: i64,
    retains: i64,
    detaches: i64,
}

/// Upper bounds on the sites `--show-costs` reports in a workload and the
/// library code it instantiates. The probe and `Display` implementations are
/// not on a request's path and are not counted.
struct SiteBudget {
    /// Sites that always copy or retain a value with an owner to count.
    copies: usize,
    /// Sites that detach a value only if it is shared when they run.
    detaches: usize,
}

type Counts = BTreeMap<String, i64>;

fn fixture(name: &str) -> PathBuf {
    support::repo_root()
        .join("tools/hew-cli/tests/fixtures/request_costs")
        .join(format!("{name}.hew"))
}

/// Parse `WINDOW label key=value...` lines, in order, by label.
fn parse_windows(stdout: &str) -> BTreeMap<String, Vec<Counts>> {
    let mut windows: BTreeMap<String, Vec<Counts>> = BTreeMap::new();
    for line in stdout.lines() {
        let Some(rest) = line.trim().strip_prefix("WINDOW ") else {
            continue;
        };
        let (label, fields) = rest.split_once(' ').expect("a labelled window");
        let counts = fields
            .split_whitespace()
            .map(|field| {
                let (key, value) = field.split_once('=').expect("key=value");
                (key.to_owned(), value.parse().expect("an integer count"))
            })
            .collect();
        windows.entry(label.to_owned()).or_default().push(counts);
    }
    windows
}

/// The cost of one round: for each counter, the median over the pairs of what
/// the extra rounds added.
fn per_round(label: &str, windows: &[Counts]) -> Counts {
    assert_eq!(windows.len(), 2 * PAIRS, "{label} window count");
    windows[0]
        .keys()
        .map(|key| {
            let mut deltas: Vec<i64> = windows
                .chunks_exact(2)
                .map(|pair| pair[1][key] - pair[0][key])
                .collect();
            deltas.sort_unstable();
            let median = deltas[PAIRS / 2];
            (
                key.clone(),
                (median + EXTRA_ROUNDS / 2).div_euclid(EXTRA_ROUNDS),
            )
        })
        .collect()
}

/// Build and run a workload that succeeds at one optimization level.
fn measure(name: &str, opt_level: &str) -> BTreeMap<String, Counts> {
    measure_until_exit(name, opt_level, 0)
}

/// Build and run a workload that ends with `status` at one optimization level.
fn measure_until_exit(name: &str, opt_level: &str, status: i32) -> BTreeMap<String, Counts> {
    require_codegen();
    let dir = support::tempdir();
    let binary = hew_testutil::compiled_binary_path(dir.path(), name);
    let mut build = hew_command();
    build
        .args([
            "build",
            crate::support::LINK,
            "--opt-level",
            opt_level,
            "-o",
        ])
        .arg(&binary)
        .arg(fixture(name))
        .current_dir(dir.path());
    let output = run_bounded_command(build, format!("hew build -O{opt_level} {name}"));
    assert_success(&output, &format!("build {name} at O{opt_level}"));

    let mut run = Command::new(&binary);
    run.env("HEW_OBSERVE", "1")
        .env("HEW_WORKERS", "1")
        .env_remove("HEW_DETERMINISTIC");
    let output = run_bounded_command(run, format!("run {name} at O{opt_level}"));
    assert_eq!(
        output.status.code(),
        Some(status),
        "run {name} at O{opt_level}\n{}",
        support::describe_output(&output)
    );
    parse_windows(&String::from_utf8_lossy(&output.stdout))
        .into_iter()
        .map(|(label, windows)| {
            let counts = per_round(&label, &windows);
            eprintln!("{label} O{opt_level} per round: {counts:?}");
            (label, counts)
        })
        .collect()
}

/// Hold every window a workload prints to its budget. `checksum` is the sum a
/// correct round returns, which proves the work was done.
fn assert_rounds(name: &str, cases: &[(&str, i64, RoundBudget)]) {
    for opt_level in ["0", "2"] {
        let measured = measure(name, opt_level);
        assert_eq!(measured.len(), cases.len(), "{name} cases: {measured:?}");
        for (label, checksum, budget) in cases {
            let counts = &measured[*label];
            assert_eq!(
                counts["checksum"], *checksum,
                "{label} O{opt_level} checksum"
            );
            assert_eq!(
                counts["allocations"], counts["frees"],
                "{label} O{opt_level} must free what each round allocates"
            );
            for (key, limit) in [
                ("allocations", budget.allocations),
                ("string_bytes", budget.string_bytes),
                ("string_retains", budget.string_retains),
                ("slots", budget.slots),
                ("retains", budget.retains),
                ("detaches", budget.detaches),
            ] {
                if key == "allocations" && !stackful_host() {
                    continue;
                }
                assert!(
                    counts[key] <= limit,
                    "{label} O{opt_level} costs {} {key} per round; the budget is {limit}",
                    counts[key]
                );
            }
        }
    }
}

/// Hold the copy and detach sites on a workload's request path to a budget.
fn assert_sites(name: &str, budget: &SiteBudget) {
    let mut check = hew_command();
    check
        .args(["check", "--show-costs", "--format", "json"])
        .arg(fixture(name));
    let output = run_bounded_command(check, format!("hew check --show-costs {name}"));
    assert_success(&output, &format!("cost report for {name}"));
    let report: Value = serde_json::from_slice(&output.stdout).expect("a JSON cost report");

    let mut copies = Vec::new();
    let mut detaches = Vec::new();
    for event in report["events"].as_array().expect("cost events") {
        let Some(file) = event["file"]
            .as_str()
            .and_then(|file| Path::new(file).file_name()?.to_str())
        else {
            continue;
        };
        let callable = event["callable"].as_str().expect("a named callable");
        let method = callable.split('<').next().unwrap_or(callable);
        if file == "probe.hew" || method.rsplit('.').next() == Some("fmt") {
            continue;
        }
        let site = format!(
            "{file}:{} {}",
            event["span"]["start_line"],
            event["detail"].as_str().expect("a described cost"),
        );
        match event["action"].as_str().expect("a named action") {
            "retain" | "structural_copy" | "element_copy" | "deep_copy" | "user_clone" => {
                copies.push(site);
            }
            "conditional_detach" => detaches.push(site),
            _ => {}
        }
    }
    eprintln!(
        "{name} sites: {} copies, {} detaches",
        copies.len(),
        detaches.len()
    );
    for (kind, sites, limit) in [
        ("copy", copies, budget.copies),
        ("detach", detaches, budget.detaches),
    ] {
        assert!(!sites.is_empty(), "{name} reported no {kind} sites");
        assert!(
            sites.len() <= limit,
            "{name} has {} {kind} sites; the budget is {limit}:\n{}",
            sites.len(),
            sites.join("\n")
        );
    }
}

/// One operation of known cost per counter. A counter that stopped moving
/// would otherwise satisfy every budget below.
#[test]
fn known_operations_move_every_counter() {
    for opt_level in ["0", "2"] {
        let counts = &measure("calibration", opt_level)["calibration"];
        assert_eq!(counts["string_bytes"], 8, "one eight-byte join: {counts:?}");
        assert_eq!(
            counts["string_retains"], 1,
            "one string held twice: {counts:?}"
        );
        assert_eq!(counts["detaches"], 1, "one shared write: {counts:?}");
        assert_eq!(
            counts["element_bytes"], 32,
            "the write copies four integers: {counts:?}"
        );
        assert!(counts["retains"] >= 1, "one shared vector: {counts:?}");
        assert!(counts["slots"] >= 1, "one map traversal: {counts:?}");
        assert!(
            counts["allocations"] >= 2,
            "a joined string and a detached vector: {counts:?}"
        );
    }
}

#[test]
fn json_transform_stays_within_its_budget() {
    // One request per round.
    assert_rounds(
        "json_transform",
        &[
            (
                "json_typed",
                268,
                RoundBudget {
                    allocations: 31,
                    string_bytes: 0,
                    string_retains: 0,
                    slots: 0,
                    retains: 0,
                    detaches: 0,
                },
            ),
            (
                "json_dynamic",
                268,
                RoundBudget {
                    allocations: 63,
                    string_bytes: 0,
                    string_retains: 0,
                    slots: 0,
                    retains: 0,
                    detaches: 0,
                },
            ),
        ],
    );
    assert_sites(
        "json_transform",
        &SiteBudget {
            copies: 2,
            detaches: 18,
        },
    );
}

#[test]
fn http_routing_stays_within_its_budget() {
    // Eight requests per round.
    assert_rounds(
        "http_routing",
        &[(
            "http_routing",
            747,
            RoundBudget {
                allocations: 129,
                // Includes the formatted appends the counter covers since #4307:
                // the f-string segments, and the text they move when they grow it.
                string_bytes: 2040,
                string_retains: 46,
                slots: 0,
                retains: 9,
                detaches: 0,
            },
        )],
    );
    assert_sites(
        "http_routing",
        &SiteBudget {
            copies: 15,
            detaches: 37,
        },
    );
}

#[test]
fn a_flood_of_header_lines_is_refused_without_reading_them_all() {
    // One check of a head with 16,000 lines per round. Reading a line as text
    // costs a string, so refusing the head must cost none. A check may
    // share the whole text with a helper once or twice.
    let refused = |string_retains| RoundBudget {
        allocations: 0,
        string_bytes: 0,
        string_retains,
        slots: 0,
        retains: 0,
        detaches: 0,
    };
    assert_rounds(
        "http_header_flood",
        &[("open_head", 1, refused(2)), ("whole_head", 1, refused(2))],
    );
}

#[test]
fn frame_relay_stays_within_its_budget() {
    // Four frames and seven deliveries per round.
    assert_rounds(
        "frame_relay",
        &[(
            "frame_relay",
            862,
            RoundBudget {
                allocations: 121,
                string_bytes: 0,
                string_retains: 15,
                slots: 0,
                retains: 7,
                detaches: 0,
            },
        )],
    );
    assert_sites(
        "frame_relay",
        &SiteBudget {
            copies: 19,
            detaches: 14,
        },
    );
}

#[test]
fn query_loop_stays_within_its_budget() {
    // Four statements per round.
    assert_rounds(
        "query_loop",
        &[(
            "query_loop",
            1324,
            RoundBudget {
                allocations: 84,
                string_bytes: 0,
                string_retains: 9,
                slots: 0,
                retains: 19,
                detaches: 0,
            },
        )],
    );
    assert_sites(
        "query_loop",
        &SiteBudget {
            copies: 11,
            detaches: 18,
        },
    );
}

/// Ratchet: the measured cost of one ask made inside `scope within`, not a
/// figure from HEW-SPEC-2026 §1.3, whose 2 allocations cover a plain ask. The
/// scope and the scope it opens for its body each make a task scope, an
/// invocation context, a wait and a release driver (8). The deadline makes a
/// sleep, a timer entry and a wake target for the scope (3), and the ask its
/// request record (1) and its own deadline sleep with a timer-index node (4).
/// Cancellation observers that outgrow their inline slot (3) and the turn's
/// span stack (1) make up the rest.
const DEADLINE_MET_RATCHET: i64 = 20;

/// Ratchet: the measured cost of spawning an actor, asking it once while its
/// handler traps, and waiting for it to stop. The round pays for the actor's
/// record, mailbox, completion, Rc ledgers, invocation and construction
/// state; the fault, its failure record, source site and frame names; the
/// worker's crash handling and the fault's report; the failure snapshot the
/// caller's `ActorError.Trapped` copies; and the wait for the stop.
const HANDLER_TRAPPED_RATCHET: i64 = 44;

#[test]
fn asks_with_a_deadline_or_a_trapped_handler_stay_within_their_budgets() {
    if !stackful_host() {
        return;
    }
    for opt_level in ["0", "2"] {
        // A program whose actors crashed exits with 1.
        let measured = measure_until_exit("ask_endings", opt_level, 1);
        for (label, ratchet) in [
            ("deadline_met", DEADLINE_MET_RATCHET),
            ("handler_trapped", HANDLER_TRAPPED_RATCHET),
        ] {
            let counts = &measured[label];
            assert_eq!(counts["checksum"], 1, "{label} O{opt_level} outcome");
            assert!(
                counts["allocations"] <= ratchet,
                "{label} O{opt_level} costs {} allocations per ask; the ratchet is {ratchet}",
                counts["allocations"]
            );
        }
    }
}

#[test]
fn row_loops_stay_within_their_budgets() {
    // Sixteen rows per round. A loop that reads, moves or edits rows must not
    // pay for either of the other two.
    let budget = |allocations, retains| RoundBudget {
        allocations,
        string_bytes: 0,
        string_retains: 0,
        slots: 0,
        retains,
        detaches: 0,
    };
    assert_rounds(
        "row_loops",
        &[
            ("read_rows", 48, budget(0, 17)),
            ("move_rows", 16, budget(40, 0)),
            ("edit_rows", 4, budget(40, 0)),
        ],
    );
}

#[test]
fn rebuilding_a_value_changes_its_parts_in_place() {
    // Sixteen steps per round. A step that copied the collection it changes
    // would show here as a detach, and would make the loop quadratic.
    let budget = |allocations| RoundBudget {
        allocations,
        string_bytes: 0,
        string_retains: 0,
        slots: 0,
        retains: 0,
        detaches: 0,
    };
    assert_rounds(
        "value_rebuilds",
        &[
            ("field", 16, budget(4)),
            ("parameter", 16, budget(4)),
            ("chained", 16, budget(4)),
            ("nested", 16, budget(5)),
            ("enum_parameter", 16, budget(4)),
            ("matched_local", 16, budget(4)),
            ("field_store", 16, budget(4)),
            ("destructured", 16, budget(4)),
            ("numbered_arm", 16, budget(4)),
            ("matched_generic", 16, budget(4)),
        ],
    );
}
