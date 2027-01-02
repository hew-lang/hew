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

use crate::support;

use hew_compile::{FrontendOptions, SourceAnalysisBatch};
use std::fs;
use std::path::Path;
use std::process::Command;

use support::{hew_binary, repo_root, strip_ansi};

const FIXTURES: &str = "tools/hew-cli/tests/fixtures/newcomer_diagnostics";

fn checker() -> impl FnMut(&str, &str, i32) -> String {
    let mut batch = SourceAnalysisBatch::new(FrontendOptions {
        module_search_paths: Some(vec![repo_root().to_owned()]),
        ..FrontendOptions::default()
    });
    move |source, label, status| {
        let checked = hew_cli::check_source_for_diagnostics(&mut batch, source, label);
        assert_eq!(checked.exit_code, status, "{label}: {}", checked.text);
        strip_ansi(&checked.text)
    }
}

/// Compare one fixture with its snapshot, or rewrite the snapshot.
fn snapshot_mismatch(
    check: &mut impl FnMut(&str, &str, i32) -> String,
    source: &Path,
    bless: bool,
) -> Option<String> {
    let relative = source
        .strip_prefix(repo_root())
        .expect("fixture lies under the repository");
    let warning = relative
        .parent()
        .is_some_and(|parent| parent.ends_with("warn"));
    // The success line and the repair count belong to the command. Parse
    // errors, the missing spawn and the missing impl have repairs against the
    // physical file.
    // Record new snapshots from the command as well.
    let parse_error = relative.parent().is_some_and(|dir| dir.ends_with("reject"));
    let actual = if bless
        || warning
        || parse_error
        || relative.ends_with("actor_without_spawn.hew")
        || relative.ends_with("trait_default_without_impl.hew")
    {
        let output = Command::new(hew_binary())
            .arg("check")
            .arg(relative)
            .env("NO_COLOR", "1")
            .current_dir(repo_root())
            .output()
            .unwrap();
        assert_eq!(
            output.status.code(),
            Some(i32::from(!warning)),
            "{}",
            support::describe_output(&output)
        );
        let label = relative.to_str().unwrap();
        strip_ansi(&String::from_utf8_lossy(&output.stderr))
            .replace(label, &label.replace('\\', "/"))
    } else {
        let label = relative.to_str().unwrap().replace('\\', "/");
        check(&fs::read_to_string(source).unwrap(), &label, 1)
    };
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

    let mismatches = std::thread::Builder::new()
        .stack_size(hew_compile::COMPILER_STACK_SIZE)
        .spawn(move || {
            let mut check = checker();
            sources
                .iter()
                .filter_map(|source| snapshot_mismatch(&mut check, source, bless))
                .collect::<Vec<_>>()
        })
        .unwrap()
        .join()
        .unwrap();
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
    let mut check = checker();
    let label = "reader.hew";
    for (call, unused) in [
        ("let _reader = peer.receive_service<Reader>();", false),
        ("peer.close();", false),
        (r#"let _reader = Node.lookup<Reader>("reader");"#, true),
        ("", true),
    ] {
        let stderr = check(
            &format!(
                r#"import std.net as transport;
                 interface Reader {{ receive fn read() -> i64; }}
                 fn main() {{
                     let id = Node.id().expect("running node");
                     let peer = Node.peer(id).expect("admitted peer");
                     {call}
                 }}"#
            ),
            label,
            0,
        );
        assert_eq!(stderr.contains("unused import"), unused, "{call}: {stderr}");
    }
}

#[test]
fn service_acquire_is_an_unknown_function() {
    let mut check = checker();
    let label = "reader.hew";
    let diagnostic = check(
        r#"import std.net.service;
           interface Reader { receive fn read() -> i64; }
           fn main() {
               let _reader = service.acquire<Reader>("reader");
           }"#,
        label,
        1,
    );
    assert!(
        diagnostic.contains("acquire")
            && (diagnostic.contains("undefined function") || diagnostic.contains("no function")),
        "{diagnostic}"
    );
}

#[test]
fn literal_braces_and_corrected_calls_check_cleanly() {
    let mut check = checker();
    let label = "print.hew";
    let diagnostic = check(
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
        label,
        0,
    );
    assert!(!diagnostic.contains("warning"), "{diagnostic}");
}

#[test]
fn print_help_covers_all_slots_and_the_suggested_call_checks() {
    let mut check = checker();
    let label = "print.hew";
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
        let diagnostic = check(&program(call), label, status);
        assert_eq!(
            diagnostic.matches(correction).count(),
            hints,
            "{diagnostic}"
        );
        let corrected = check(&program(correction), label, 0);
        assert!(!corrected.contains("warning"), "{corrected}");
    }
}

#[test]
fn print_help_needs_a_valid_interpolation_or_call() {
    let mut check = checker();
    let label = "print.hew";
    let diagnostic = check(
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
        label,
        1,
    );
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
    let mut check = checker();
    let label = "separate.hew";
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
        let diagnostic = check(
            &format!("fn takes_number(x: i64) -> i64 {{ x }} fn main() {{ {body} }}"),
            label,
            1,
        );
        assert_eq!(diagnostic.matches("error[").count(), 2, "{diagnostic}");
        assert!(
            diagnostic.contains(first) && diagnostic.contains(second),
            "{diagnostic}"
        );
    }
}

#[test]
fn uncalled_function_help_follows_the_operand() {
    let mut check = checker();
    let label = "operand.hew";
    let diagnostic = check(
        r#"fn count() -> i64 { 2 }
        fn main() {
            println(f"count = {count}");
            println(2 + count);
        }"#,
        label,
        1,
    );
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
