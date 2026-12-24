//! Snapshot tests for the diagnostics a newcomer meets first.
//!
//! Each `tests/fixtures/newcomer_diagnostics/<name>.hew` (or `reject/<name>.hew`
//! for a source that does not parse) holds one common mistake, and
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
    let output = Command::new(hew_binary())
        .args(["check", relative.to_str().expect("fixture path is UTF-8")])
        .env("NO_COLOR", "1")
        .current_dir(repo_root())
        .output()
        .expect("hew check must run");
    assert_eq!(
        output.status.code(),
        Some(1),
        "{} must be refused with a user error:\n{}",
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
    let actual = rendered_check(relative);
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
    let mut sources: Vec<_> = [directory.clone(), directory.join("reject")]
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
