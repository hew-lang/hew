//! Snapshot tests for the diagnostics a newcomer meets first.
//!
//! Each `tests/fixtures/newcomer_diagnostics/<name>.hew` (or `reject/<name>.hew`
//! for a parse error or `warn/<name>.hew` for a warning) holds one mistake, and
//! `<name>.stderr` holds the complete `hew check` output for it: message,
//! span, notes and help. A change to any of them shows up here as a
//! diff to review rather than as a silent regression.
//!
//! To accept new output after an intended wording change, run with
//! `HEW_BLESS_DIAGNOSTICS=1` and review the rewritten `.stderr` files.

mod support;

use std::fs;
use std::path::Path;
use std::process::Command;

use support::{hew_binary, repo_root, strip_ansi};

const FIXTURES: &str = "hew-cli/tests/fixtures/newcomer_diagnostics";

fn rendered_check(relative: &Path) -> String {
    rendered_check_with_status(relative, 1)
}

fn rendered_check_with_status(relative: &Path, status: i32) -> String {
    let output = Command::new(hew_binary())
        .args(["check", relative.to_str().expect("fixture path is UTF-8")])
        .env("NO_COLOR", "1")
        .current_dir(repo_root())
        .output()
        .expect("hew check must run");
    assert_eq!(
        output.status.code(),
        Some(status),
        "unexpected check status for {}:\n{}",
        relative.display(),
        String::from_utf8_lossy(&output.stderr)
    );
    // Diagnostics name the file as it was written on the command line; the
    // snapshot spells it with `/` separators on every host.
    let written = relative.display().to_string();
    strip_ansi(&String::from_utf8_lossy(&output.stderr))
        .replace(&written, &written.replace('\\', "/"))
}

/// Compare one fixture with its snapshot, or rewrite the snapshot.
fn snapshot_mismatch(source: &Path, bless: bool) -> Option<String> {
    let relative = source
        .strip_prefix(repo_root())
        .expect("fixture lies under the repository");
    let warning = relative
        .parent()
        .is_some_and(|parent| parent.ends_with("warn"));
    let actual = rendered_check_with_status(relative, i32::from(!warning));
    let snapshot = source.with_extension("stderr");
    if bless {
        fs::write(&snapshot, &actual).expect("write snapshot");
        return None;
    }
    let expected = fs::read_to_string(&snapshot).unwrap_or_else(|_| {
        panic!(
            "missing snapshot {}; run with HEW_BLESS_DIAGNOSTICS=1 to create it",
            snapshot.display()
        )
    });
    (expected != actual).then(|| format!("--- {}\n+++ actual\n{actual}", snapshot.display()))
}

#[test]
fn newcomer_diagnostics_match_their_snapshots() {
    let bless = std::env::var_os("HEW_BLESS_DIAGNOSTICS").is_some();
    // Fixtures that do not parse live under `reject/`, which keeps them out of
    // the formatter's corpus.
    let directory = repo_root().join(FIXTURES);
    let mut sources: Vec<_> = [
        directory.clone(),
        directory.join("reject"),
        directory.join("warn"),
    ]
    .iter()
    .flat_map(|directory| fs::read_dir(directory).expect("read fixture directory"))
    .map(|entry| entry.expect("fixture entry").path())
    .filter(|path| path.extension().is_some_and(|ext| ext == "hew"))
    .collect();
    sources.sort();
    assert!(!sources.is_empty(), "no fixtures in {FIXTURES}");

    let workers = std::thread::available_parallelism().map_or(1, usize::from);
    let mismatches: Vec<String> = std::thread::scope(|scope| {
        let running: Vec<_> = sources
            .chunks(sources.len().div_ceil(workers))
            .map(|sources| {
                scope.spawn(move || {
                    sources
                        .iter()
                        .filter_map(|source| snapshot_mismatch(source, bless))
                        .collect::<Vec<_>>()
                })
            })
            .collect();
        running
            .into_iter()
            .flat_map(|worker| worker.join().expect("snapshot worker"))
            .collect()
    });
    assert!(
        mismatches.is_empty(),
        "diagnostic snapshots differ (rerun with HEW_BLESS_DIAGNOSTICS=1 to accept):\n\n{}",
        mismatches.join("\n")
    );
}

/// `Node.peer` returns an inferred handle. Both a runtime method and a
/// source method on that handle need the module that declares them.
/// Named lookup is a prelude operation and leaves that import unused.
#[test]
fn runtime_bound_method_call_uses_its_import() {
    let dir = support::tempdir();
    let source = dir.path().join("reader.hew");
    for (call, unused) in [
        ("let _reader = peer.receive_service<Reader>();", false),
        ("peer.close();", false),
        (r#"let _reader = Node.lookup<Reader>("reader");"#, true),
        ("", true),
    ] {
        fs::write(
            &source,
            format!(
                r#"import std.net as transport;
                 interface Reader {{ receive fn read() -> i64; }}
                 fn main() {{
                     let id = Node.id().expect("running node");
                     let peer = Node.peer(id).expect("admitted peer");
                     {call}
                 }}"#
            ),
        )
        .unwrap();
        let output = Command::new(hew_binary())
            .arg("check")
            .arg(&source)
            .env("NO_COLOR", "1")
            .current_dir(repo_root())
            .output()
            .expect("hew check must run");
        let stderr = strip_ansi(&String::from_utf8_lossy(&output.stderr));
        assert!(output.status.success(), "{stderr}");
        assert_eq!(stderr.contains("unused import"), unused, "{call}: {stderr}");
    }
}

#[test]
fn service_acquire_is_an_unknown_function() {
    let dir = support::tempdir();
    let source = dir.path().join("reader.hew");
    fs::write(
        &source,
        r#"import std.net.service;
           interface Reader { receive fn read() -> i64; }
           fn main() {
               let _reader = service.acquire<Reader>("reader");
           }"#,
    )
    .unwrap();
    let diagnostic = rendered_check(&source);
    assert!(
        diagnostic.contains("acquire")
            && (diagnostic.contains("undefined function") || diagnostic.contains("no function")),
        "{diagnostic}"
    );
}

#[test]
fn literal_braces_and_corrected_calls_check_cleanly() {
    let dir = support::tempdir();
    let source = dir.path().join("print.hew");
    fs::write(
        &source,
        r#"import std.math;
        fn answer() -> i64 { 42 }
        fn show(value: i64) { println(value); }
        fn main() {
            println("x = {x}");
            let x = 42;
            println("{x}");
            println(f"x = {x}");
            let count = 3;
            println(f"{count}");
            println(math.pi());
            show(answer());
            let callback: fn() -> i64 = answer;
            println(callback());
        }"#,
    )
    .unwrap();
    let diagnostic = rendered_check_with_status(&source, 0);
    assert!(!diagnostic.contains("warning"), "{diagnostic}");
}

#[test]
fn print_help_covers_all_slots_and_the_suggested_call_checks() {
    let dir = support::tempdir();
    let source = dir.path().join("print.hew");
    for (bindings, call, correction, status, hints) in [
        (
            r#"let s = "a"; let n = 3;"#,
            r#"println("{n} {s}")"#,
            r#"println(f"{n} {s}")"#,
            0,
            2,
        ),
        (
            "let a = 1; let b = 2;",
            r#"println("{}, {}", a, b)"#,
            r#"println(f"{a}, {b}")"#,
            1,
            1,
        ),
        (
            "let x = 1; let y = 2; println(x);",
            r#"println("{x} + {y} + {y}")"#,
            r#"println(f"{x} + {y} + {y}")"#,
            0,
            1,
        ),
    ] {
        let program = |line: &str| format!("fn main() {{ {bindings} {line}; }}");
        fs::write(&source, program(call)).unwrap();
        let diagnostic = rendered_check_with_status(&source, status);
        assert_eq!(
            diagnostic.matches(correction).count(),
            hints,
            "{diagnostic}"
        );
        fs::write(&source, program(correction)).unwrap();
        let corrected = rendered_check_with_status(&source, 0);
        assert!(!corrected.contains("warning"), "{corrected}");
    }
}

#[test]
fn print_help_needs_a_valid_interpolation_or_call() {
    let dir = support::tempdir();
    let source = dir.path().join("print.hew");
    fs::write(
        &source,
        r#"fn number() -> i64 { 3 }
        fn twice(x: i64) -> i64 { x * 2 }
        fn main() {
            let values = [1, 2];
            let n = 3;
            println("list = {values}");
            println("{n} {values}");
            println("{n} {missing}");
            println("{n} {{n}}");
            println("{n} {n:?}");
            println("{n} \\{n}");
            println("{n} {}", 1);
            println("{} {}", 1, [1, 2]);
            println("{} {}", 1, 2, 3);
            println("{}", [1, 2]);
            println("{} {}", 1);
            println("{}", twice(false));
            println(twice);
            let _text: string = twice;
            let _wrong: bool = number;
        }"#,
    )
    .unwrap();
    let diagnostic = rendered_check(&source);
    assert!(!diagnostic.contains("println(f\""), "{diagnostic}");
    assert!(!diagnostic.contains("twice()"), "{diagnostic}");
    assert!(
        !diagnostic
            .lines()
            .any(|line| line.contains("help:") && line.contains("number()")),
        "{diagnostic}"
    );
    assert!(
        diagnostic.contains("call it with 1 argument"),
        "{diagnostic}"
    );
}

#[test]
fn independent_errors_on_one_line_survive() {
    let dir = support::tempdir();
    let source = dir.path().join("separate.hew");
    for (body, first, second) in [
        (
            "yield 1; let _n: i64 = false;",
            "E_YIELD_OUTSIDE_GENERATOR",
            "E_TYPE_MISMATCH",
        ),
        (
            "yield takes_number(false);",
            "E_YIELD_OUTSIDE_GENERATOR",
            "E_TYPE_MISMATCH",
        ),
        (
            "let _xs = []; let _ys = [];",
            "E_TYPE_ANNOTATION_NEEDED",
            "E_TYPE_ANNOTATION_NEEDED",
        ),
    ] {
        fs::write(
            &source,
            format!("fn takes_number(x: i64) -> i64 {{ x }} fn main() {{ {body} }}"),
        )
        .unwrap();
        let diagnostic = rendered_check(&source);
        assert_eq!(diagnostic.matches("error[").count(), 2, "{diagnostic}");
        assert!(
            diagnostic.contains(first) && diagnostic.contains(second),
            "{diagnostic}"
        );
    }
}

#[test]
fn uncalled_function_help_follows_the_operand() {
    let dir = support::tempdir();
    let source = dir.path().join("operand.hew");
    fs::write(
        &source,
        r#"fn count() -> i64 { 2 }
        fn main() {
            println(f"count = {count}");
            println(2 + count);
        }"#,
    )
    .unwrap();
    let diagnostic = rendered_check(&source);
    assert_eq!(diagnostic.matches("error[").count(), 2, "{diagnostic}");
    assert_eq!(
        diagnostic
            .lines()
            .filter(|line| line.contains("help:") && line.contains("count()"))
            .count(),
        2,
        "{diagnostic}"
    );
}
