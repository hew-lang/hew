//! `hew playground` — curated playground example management tools.
//!
//! # Subcommands
//!
//! * `hew tool playground-verify [--manifest PATH] [--timeout DURATION]`
//!
//!   Iterates the curated manifest, compiles and runs every example whose
//!   `capabilities.wasi` is `"runnable"`, and checks its stdout against the
//!   checked-in `.expected` file.  Examples marked `"unsupported"` are
//!   reported as skipped; no other capability values are treated as runnable.
//!
//! # Invariants preserved
//!
//! * `capabilities.browser` is analysis-only metadata and is never examined
//!   here — the browser path has no local runtime counterpart.
//! * The `"unsupported"` distinction is explicit: skipped entries are counted
//!   separately from passing ones so regressions are visible.
//! * This command does NOT start a server, JIT, or HTTP endpoint.

use std::path::{Path, PathBuf};
use std::time::Duration;

use serde::Deserialize;

// ---------------------------------------------------------------------------
// Manifest schema
// ---------------------------------------------------------------------------

/// A single entry in the playground manifest JSON.
#[derive(Debug, Deserialize)]
pub struct ManifestEntry {
    pub id: String,
    pub source_path: String,
    pub expected_path: String,
    pub capabilities: Capabilities,
}

/// Per-entry runtime capability flags.
#[derive(Debug, Deserialize)]
pub struct Capabilities {
    /// `"runnable"` | `"unsupported"` — local WASI / native execution.
    pub wasi: String,
    // `browser` is intentionally not stored — it is analysis-only metadata
    // and has no bearing on local verification.
}

// ---------------------------------------------------------------------------
// Verification result types
// ---------------------------------------------------------------------------

#[derive(Debug)]
enum VerifyOutcome {
    Pass,
    Fail { actual: String, expected: String },
    RunError(String),
    IoError(String),
}

struct EntryResult {
    id: String,
    outcome: EntryOutcome,
}

#[derive(Debug)]
enum EntryOutcome {
    Skipped,
    Verified(VerifyOutcome),
}

// ---------------------------------------------------------------------------
// Public entry point
// ---------------------------------------------------------------------------

/// Run the `hew tool playground-verify` subcommand.
pub fn cmd_playground_verify(args: &crate::args::PlaygroundVerifyArgs) {
    let timeout = crate::util::parse_timeout(&args.timeout).unwrap_or_else(|e| {
        eprintln!("Error: {e}");
        std::process::exit(1);
    });

    // Resolve manifest path.
    let manifest_path = args
        .manifest
        .clone()
        .unwrap_or_else(|| PathBuf::from("examples/playground/manifest.json"));

    let manifest_dir = manifest_path
        .parent()
        .unwrap_or_else(|| Path::new("."))
        .to_path_buf();

    // Parse manifest.
    let manifest_src = std::fs::read_to_string(&manifest_path).unwrap_or_else(|e| {
        eprintln!(
            "Error: cannot read manifest '{}': {e}",
            manifest_path.display()
        );
        std::process::exit(1);
    });
    let entries: Vec<ManifestEntry> = serde_json::from_str(&manifest_src).unwrap_or_else(|e| {
        eprintln!(
            "Error: cannot parse manifest '{}': {e}",
            manifest_path.display()
        );
        std::process::exit(1);
    });

    // Run verification. An empty manifest never reaches `verify_entry` — an
    // empty `results` falls straight into `fail_closed_reason`'s "nothing was
    // verified" branch below, so there is exactly one place that decides
    // "did this run check anything real".
    let results = run_verify(&entries, &manifest_dir, timeout);
    print_results(&results);

    if let Some(message) = fail_closed_reason(&results) {
        eprintln!("Error: {message}");
        std::process::exit(1);
    }
}

/// Decide whether a completed run must fail the process even though no entry
/// reported `Fail`/`RunError`/`IoError`, and name why.
///
/// Fails closed: an empty manifest, or a run where nothing passed (every
/// entry skipped — e.g. a manifest regeneration or a capabilities flip
/// emptied the runnable set), must not exit 0. A gate that goes green having
/// verified nothing is worse than one that never ran; `failed > 0` alone
/// does not catch either case, since both have zero failures too. The two
/// are named with distinct messages so a reader can tell "there was nothing
/// to check" from "everything present was skipped".
fn fail_closed_reason(results: &[EntryResult]) -> Option<&'static str> {
    if results.is_empty() {
        return Some("manifest contains no entries");
    }

    let failed = results
        .iter()
        .filter(|r| {
            matches!(
                &r.outcome,
                EntryOutcome::Verified(
                    VerifyOutcome::Fail { .. }
                        | VerifyOutcome::RunError(_)
                        | VerifyOutcome::IoError(_)
                )
            )
        })
        .count();
    if failed > 0 {
        return Some("one or more entries failed verification");
    }

    let passed = results
        .iter()
        .filter(|r| matches!(&r.outcome, EntryOutcome::Verified(VerifyOutcome::Pass)))
        .count();
    if passed == 0 {
        return Some("every manifest entry was skipped; nothing was verified");
    }

    None
}

// ---------------------------------------------------------------------------
// Core verification logic
// ---------------------------------------------------------------------------

fn run_verify(
    entries: &[ManifestEntry],
    manifest_dir: &Path,
    timeout: Duration,
) -> Vec<EntryResult> {
    entries
        .iter()
        .map(|entry| {
            let outcome = verify_entry(entry, manifest_dir, timeout);
            EntryResult {
                id: entry.id.clone(),
                outcome,
            }
        })
        .collect()
}

/// Format the error message for a program that exited with a non-zero status.
///
/// The format matches how `exit_eval_error` (via `emit_runtime_failure_output`)
/// surfaces both stdout and stderr — both streams are included in the message
/// when non-empty.
fn format_runtime_failure_message(
    exit_code: i32,
    signal: Option<i32>,
    stdout: &str,
    stderr: &str,
) -> String {
    let header = if stderr.is_empty() {
        // No child stderr to show — synthesise the cause (e.g. signal-killed
        // arithmetic trap) so the failure is not reported as a bare status.
        crate::eval::repl::describe_runtime_failure(exit_code, signal)
    } else {
        format!("program exited with status {exit_code}")
    };
    format!(
        "{header}{}{}",
        if stdout.is_empty() {
            String::new()
        } else {
            format!("\nstdout:\n{stdout}")
        },
        if stderr.is_empty() {
            String::new()
        } else {
            format!("\nstderr:\n{stderr}")
        },
    )
}

fn verify_entry(entry: &ManifestEntry, manifest_dir: &Path, timeout: Duration) -> EntryOutcome {
    if entry.capabilities.wasi != "runnable" {
        return EntryOutcome::Skipped;
    }

    let source_path = manifest_dir.join(&entry.source_path);
    let expected_path = manifest_dir.join(&entry.expected_path);

    // Read expected output first — a missing .expected file is an IO error,
    // not a test failure, so it counts as a configuration problem.
    let expected = match std::fs::read_to_string(&expected_path) {
        Ok(s) => s,
        Err(e) => {
            return EntryOutcome::Verified(VerifyOutcome::IoError(format!(
                "cannot read expected file '{}': {e}",
                expected_path.display()
            )));
        }
    };

    let source_path_str = source_path.display().to_string();

    // Run the source file and capture its stdout.
    let actual = match crate::eval::repl::eval_file_captured(&source_path_str, timeout, None) {
        Ok(out) => out,
        Err(crate::eval::repl::CliEvalError::Message(msg)) => {
            return EntryOutcome::Verified(VerifyOutcome::RunError(msg));
        }
        Err(crate::eval::repl::CliEvalError::DiagnosticsRendered) => {
            return EntryOutcome::Verified(VerifyOutcome::RunError(
                "compilation failed (diagnostics rendered to stderr)".to_string(),
            ));
        }
        Err(crate::eval::repl::CliEvalError::RuntimeFailure {
            stdout,
            stderr,
            exit_code,
            signal,
        }) => {
            return EntryOutcome::Verified(VerifyOutcome::RunError(
                format_runtime_failure_message(exit_code, signal, &stdout, &stderr),
            ));
        }
    };

    // Stdout must match the `.expected` file byte for byte, as it does for
    // the core-acceptance and sandbox runs of the same pair.
    if actual == expected {
        EntryOutcome::Verified(VerifyOutcome::Pass)
    } else {
        EntryOutcome::Verified(VerifyOutcome::Fail {
            actual: actual.clone(),
            expected: expected.clone(),
        })
    }
}

// ---------------------------------------------------------------------------
// Output formatting
// ---------------------------------------------------------------------------

fn print_results(results: &[EntryResult]) {
    let mut passed = 0usize;
    let mut failed = 0usize;
    let mut skipped = 0usize;

    for result in results {
        match &result.outcome {
            EntryOutcome::Skipped => {
                skipped += 1;
                println!("  SKIP {}", result.id);
            }
            EntryOutcome::Verified(VerifyOutcome::Pass) => {
                passed += 1;
                println!("  PASS {}", result.id);
            }
            EntryOutcome::Verified(VerifyOutcome::Fail { actual, expected }) => {
                failed += 1;
                eprintln!("  FAIL {}", result.id);
                eprintln!("       expected: {}", format_output_inline(expected));
                eprintln!("       actual:   {}", format_output_inline(actual));
            }
            EntryOutcome::Verified(VerifyOutcome::RunError(msg)) => {
                failed += 1;
                eprintln!("  FAIL {} — runtime error: {}", result.id, msg);
            }
            EntryOutcome::Verified(VerifyOutcome::IoError(msg)) => {
                failed += 1;
                eprintln!("  FAIL {} — i/o error: {}", result.id, msg);
            }
        }
    }

    println!();
    println!("playground verify: {passed} passed, {failed} failed, {skipped} skipped");
}

fn format_output_inline(s: &str) -> String {
    let trimmed = s.trim_end_matches('\n');
    if trimmed.contains('\n') {
        // Multi-line: show first line with an ellipsis
        let first = trimmed.lines().next().unwrap_or("");
        format!("{first:?} (…{} more lines)", trimmed.lines().count() - 1)
    } else {
        format!("{trimmed:?}")
    }
}

// ---------------------------------------------------------------------------
// Unit tests
// ---------------------------------------------------------------------------

#[cfg(test)]
mod tests {
    use super::*;

    // --- format_runtime_failure_message ---

    #[test]
    fn runtime_failure_message_includes_stderr() {
        let msg = format_runtime_failure_message(1, None, "", "fatal: segmentation fault\n");
        assert_eq!(
            msg,
            "program exited with status 1\nstderr:\nfatal: segmentation fault\n"
        );
    }

    #[test]
    fn runtime_failure_message_includes_stdout_and_stderr() {
        let msg = format_runtime_failure_message(2, None, "partial output\n", "error: oops\n");
        assert!(
            msg.contains("stdout:\npartial output\n"),
            "stdout missing from: {msg}"
        );
        assert!(
            msg.contains("stderr:\nerror: oops\n"),
            "stderr missing from: {msg}"
        );
    }

    #[test]
    fn runtime_failure_message_omits_empty_streams() {
        let msg = format_runtime_failure_message(1, None, "", "");
        assert_eq!(msg, "runtime error: program exited with status 1");
    }

    #[test]
    fn runtime_failure_message_synthesises_signal_cause() {
        // A signal-killed child with no stderr of its own must still produce a
        // message that names the terminating signal.
        let msg = format_runtime_failure_message(1, Some(8), "", "");
        assert!(
            msg.contains("signal 8") && msg.contains("divide-by-zero"),
            "expected synthesised SIGFPE cause, got: {msg}"
        );
    }

    // --- ManifestEntry deserialization ---

    #[test]
    fn manifest_entry_deserializes() {
        let json = r#"[
          {
            "id": "basics/hello_world",
            "category": "basics",
            "name": "Hello World",
            "description": "Your first Hew program",
            "source_path": "basics/hello_world.hew",
            "expected_path": "basics/hello_world.expected",
            "capabilities": {
              "browser": "analysis-only",
              "wasi": "runnable"
            }
          }
        ]"#;

        let entries: Vec<ManifestEntry> = serde_json::from_str(json).unwrap();
        assert_eq!(entries.len(), 1);
        let e = &entries[0];
        assert_eq!(e.id, "basics/hello_world");
        assert_eq!(e.source_path, "basics/hello_world.hew");
        assert_eq!(e.expected_path, "basics/hello_world.expected");
        assert_eq!(e.capabilities.wasi, "runnable");
    }

    #[test]
    fn manifest_entry_unsupported_deserializes() {
        let json = r#"[
          {
            "id": "concurrency/supervisor",
            "category": "concurrency",
            "name": "Supervisor",
            "description": "Supervision tree for fault-tolerant actors",
            "source_path": "concurrency/supervisor.hew",
            "expected_path": "concurrency/supervisor.expected",
            "capabilities": {
              "browser": "analysis-only",
              "wasi": "unsupported"
            }
          }
        ]"#;

        let entries: Vec<ManifestEntry> = serde_json::from_str(json).unwrap();
        assert_eq!(entries[0].capabilities.wasi, "unsupported");
    }

    // --- Capability filtering ---

    #[test]
    fn unsupported_entry_is_skipped() {
        let entry = ManifestEntry {
            id: "concurrency/supervisor".to_string(),
            source_path: "concurrency/supervisor.hew".to_string(),
            expected_path: "concurrency/supervisor.expected".to_string(),
            capabilities: Capabilities {
                wasi: "unsupported".to_string(),
            },
        };
        let outcome = verify_entry(&entry, Path::new("."), Duration::from_secs(5));
        assert!(matches!(outcome, EntryOutcome::Skipped));
    }

    #[test]
    fn unknown_wasi_value_is_skipped() {
        // Any value other than "runnable" is treated as not locally executable.
        let entry = ManifestEntry {
            id: "future/feature".to_string(),
            source_path: "future/feature.hew".to_string(),
            expected_path: "future/feature.expected".to_string(),
            capabilities: Capabilities {
                wasi: "partial".to_string(),
            },
        };
        let outcome = verify_entry(&entry, Path::new("."), Duration::from_secs(5));
        assert!(matches!(outcome, EntryOutcome::Skipped));
    }

    #[test]
    fn missing_expected_file_is_io_error() {
        // Create a temp source file but deliberately omit the expected file.
        let dir = tempfile::tempdir().unwrap();
        let src = dir.path().join("test.hew");
        std::fs::write(&src, "fn main() { println(\"hi\"); }\n").unwrap();

        let entry = ManifestEntry {
            id: "test/missing_expected".to_string(),
            source_path: "test.hew".to_string(),
            expected_path: "test.expected".to_string(),
            capabilities: Capabilities {
                wasi: "runnable".to_string(),
            },
        };
        let outcome = verify_entry(&entry, dir.path(), Duration::from_secs(30));
        assert!(
            matches!(outcome, EntryOutcome::Verified(VerifyOutcome::IoError(_))),
            "expected IoError when expected file is absent"
        );
    }

    // --- Fail-closed exit decision ---

    #[test]
    fn empty_manifest_fails_closed_distinctly_from_all_skipped() {
        // An empty manifest and an all-skipped run are both "nothing was
        // verified", but for different reasons — the message must tell
        // them apart so a reader knows whether to look at the manifest file
        // or at `capabilities.wasi` values.
        let empty_reason = fail_closed_reason(&[]).expect("empty manifest must fail closed");
        let all_skipped_reason = fail_closed_reason(&[EntryResult {
            id: "a".to_string(),
            outcome: EntryOutcome::Skipped,
        }])
        .expect("all-skipped run must fail closed");
        assert_ne!(empty_reason, all_skipped_reason);
        assert!(empty_reason.contains("no entries"));
        assert!(all_skipped_reason.contains("skipped"));
    }

    #[test]
    fn all_skipped_run_fails_closed() {
        // A run where every entry was skipped (e.g. `capabilities.wasi`
        // flipped away from `"runnable"` for the whole manifest) verified
        // nothing and must not report success.
        let results = vec![
            EntryResult {
                id: "a".to_string(),
                outcome: EntryOutcome::Skipped,
            },
            EntryResult {
                id: "b".to_string(),
                outcome: EntryOutcome::Skipped,
            },
        ];
        assert!(fail_closed_reason(&results).is_some());
    }

    #[test]
    fn run_with_a_pass_does_not_fail_closed() {
        // Negative control: at least one entry actually verified, so the
        // "nothing was checked" failure must not fire.
        let results = vec![
            EntryResult {
                id: "a".to_string(),
                outcome: EntryOutcome::Verified(VerifyOutcome::Pass),
            },
            EntryResult {
                id: "b".to_string(),
                outcome: EntryOutcome::Skipped,
            },
        ];
        assert_eq!(fail_closed_reason(&results), None);
    }

    #[test]
    fn a_failed_entry_fails_closed_distinctly_from_all_skipped() {
        let results = vec![EntryResult {
            id: "a".to_string(),
            outcome: EntryOutcome::Verified(VerifyOutcome::RunError("boom".to_string())),
        }];
        let reason = fail_closed_reason(&results).expect("a failure must fail the run");
        assert!(
            !reason.contains("skipped"),
            "a real failure must not be reported as an all-skipped run: {reason}"
        );
    }

    /// True if this test binary can actually resolve `libhew.a` and drive a
    /// full native compile — `verify_entry` runs the whole native
    /// compile+link+execute pipeline, which `cargo test`'s binary layout
    /// (`target/debug/deps/<hash>`, one directory deeper than the shipped
    /// `target/debug/hew`) does not always support (see the identical probe
    /// in `eval::repl::tests::require_toolchain`). Skip rather than fail
    /// when it can't.
    fn require_toolchain() -> bool {
        static OK: std::sync::OnceLock<bool> = std::sync::OnceLock::new();
        *OK.get_or_init(|| {
            let dir = tempfile::tempdir().expect("temp dir");
            let bin_name = format!("probe{}", crate::platform::exe_suffix());
            let bin_path = dir.path().join(bin_name);
            let source = "fn main() { println(\"ok\"); }\n";
            let parse_result = hew_parser::parse(source);
            if !parse_result.errors.is_empty() {
                eprintln!("playground verify_entry test skipped: probe parse failed");
                return false;
            }
            let ok = crate::compile_native_from_program(
                parse_result.program,
                source,
                "<playground-probe>",
                &bin_path,
                &crate::compile::CompileOptions::default(),
            )
            .is_ok();
            if !ok {
                eprintln!(
                    "playground verify_entry test skipped: \
                     in-process compile failed (codegen/runtime not available)"
                );
            }
            ok
        })
    }

    #[test]
    fn verify_entry_passes_for_a_file_defining_its_own_main() {
        // Regression test: a playground file's sole item is `fn main` itself
        // (the shape every real playground entry has). Before the
        // session-eval fix this hit "main is defined multiple times"
        // because the whole-file eval path always appended a synthetic
        // `fn main() {}` after the file's own definition.
        if !require_toolchain() {
            return;
        }
        let dir = tempfile::tempdir().unwrap();
        let src = dir.path().join("test.hew");
        std::fs::write(&src, "fn main() { println(\"hi\"); }\n").unwrap();
        let expected = dir.path().join("test.expected");
        std::fs::write(&expected, "hi\n").unwrap();

        let entry = ManifestEntry {
            id: "test/own_main".to_string(),
            source_path: "test.hew".to_string(),
            expected_path: "test.expected".to_string(),
            capabilities: Capabilities {
                wasi: "runnable".to_string(),
            },
        };
        let outcome = verify_entry(&entry, dir.path(), Duration::from_secs(30));
        assert!(
            matches!(outcome, EntryOutcome::Verified(VerifyOutcome::Pass)),
            "expected Pass for a file defining its own main, got: {outcome:?}"
        );
    }

    #[test]
    fn verify_entry_compares_stdout_byte_for_byte() {
        if !require_toolchain() {
            return;
        }
        let dir = tempfile::tempdir().unwrap();
        std::fs::write(
            dir.path().join("test.hew"),
            "fn main() { println(\"hi\"); }\n",
        )
        .unwrap();
        // The program prints a trailing newline that this file lacks.
        std::fs::write(dir.path().join("test.expected"), "hi").unwrap();

        let entry = ManifestEntry {
            id: "test/exact".to_string(),
            source_path: "test.hew".to_string(),
            expected_path: "test.expected".to_string(),
            capabilities: Capabilities {
                wasi: "runnable".to_string(),
            },
        };
        let outcome = verify_entry(&entry, dir.path(), Duration::from_secs(30));
        assert!(
            matches!(outcome, EntryOutcome::Verified(VerifyOutcome::Fail { .. })),
            "a missing trailing newline must fail, got: {outcome:?}"
        );
    }

    // --- Output formatting ---

    #[test]
    fn format_output_inline_single_line() {
        assert_eq!(format_output_inline("Hello, World!\n"), "\"Hello, World!\"");
    }

    #[test]
    fn format_output_inline_multiline() {
        let s = "line1\nline2\nline3\n";
        let formatted = format_output_inline(s);
        assert!(formatted.contains("\"line1\""));
        assert!(formatted.contains("2 more lines"));
    }

    #[test]
    fn format_output_inline_empty() {
        assert_eq!(format_output_inline(""), "\"\"");
    }

    // --- Manifest parsing of real manifest ---

    #[test]
    fn real_manifest_parses_and_has_runnable_entries() {
        // Locate manifest relative to repo root using CARGO_MANIFEST_DIR.
        let manifest_dir = std::path::PathBuf::from(env!("CARGO_MANIFEST_DIR"));
        let repo_root = manifest_dir.parent().unwrap();
        let manifest_path = repo_root.join("examples/playground/manifest.json");

        let src = std::fs::read_to_string(&manifest_path)
            .expect("examples/playground/manifest.json must exist");
        let entries: Vec<ManifestEntry> =
            serde_json::from_str(&src).expect("manifest must parse as JSON");

        assert!(!entries.is_empty(), "manifest must have at least one entry");

        let runnable = entries
            .iter()
            .filter(|e| e.capabilities.wasi == "runnable")
            .count();
        assert!(
            runnable > 0,
            "manifest must have at least one runnable entry"
        );
    }
}
