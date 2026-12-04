// The only test executes the Node sandbox VM, which is unix-only (see below).
#![cfg(unix)]

#[path = "support/parity_runner.rs"]
mod parity_runner;

use std::collections::BTreeSet;
use std::path::{Path, PathBuf};
use std::process::Output;
use std::sync::OnceLock;

use hew_wasm::sandbox::{compile_to_sandbox_bytecode, Diagnostic};
use serde::Deserialize;

const RUNNABLE: &str = "runnable";
const UNSUPPORTED_NATIVE_ONLY: &str = "unsupported_native_only";
const SANDBOX_PROFILE: &str = "sandbox-vm-export";
const HEW_SEED: &str = "42";

const REQUIRED_SANDBOX_EXAMPLES: &[&str] = &[
    "basics/hello_world",
    "basics/fibonacci",
    "concurrency/counter_actor",
    "concurrency/actor_pipeline",
    "concurrency/supervisor",
    "machines/traffic_light",
];

#[derive(Debug, Deserialize)]
struct ManifestEntry {
    id: String,
    source_path: PathBuf,
    expected_path: PathBuf,
    capabilities: Capabilities,
}

#[derive(Debug, Deserialize)]
struct Capabilities {
    sandbox: String,
}

// Each runnable entry must print its paired `.expected` file in the sandbox
// VM. Core acceptance compares the same file against the native build, so the
// file is the one authority both engines answer to.
//
// Windows runners do not provision the hew-sandbox-vm npm toolchain for
// this harness. `make sandbox-parity` runs it directly on a provisioned
// Linux CI runner.
#[test]
fn playground_manifest_sources_print_their_expected_output_in_the_sandbox() {
    set_test_hewpath();
    let playground_dir = playground_dir();
    let entries = load_manifest(&playground_dir);
    let mut seen_ids = BTreeSet::new();

    for entry in &entries {
        assert!(
            seen_ids.insert(entry.id.as_str()),
            "duplicate playground manifest id {}",
            entry.id
        );
        assert_manifest_entry(entry, &playground_dir);
    }

    for required_id in REQUIRED_SANDBOX_EXAMPLES {
        assert!(
            seen_ids.contains(required_id),
            "playground manifest missing required sandbox parity entry {required_id}"
        );
    }
}

fn assert_manifest_entry(entry: &ManifestEntry, playground_dir: &Path) {
    let source_path = playground_dir.join(&entry.source_path);
    let source = std::fs::read_to_string(&source_path).unwrap_or_else(|err| {
        panic!(
            "failed to read playground source {} for {}: {err}",
            source_path.display(),
            entry.id
        )
    });
    let output = compile_to_sandbox_bytecode(&source, Some(SANDBOX_PROFILE))
        .unwrap_or_else(|err| panic!("compile_to_sandbox_bytecode threw for {}: {err}", entry.id));

    match entry.capabilities.sandbox.as_str() {
        RUNNABLE => {
            assert!(
                output
                    .diagnostics
                    .iter()
                    .all(|diagnostic| diagnostic.severity != "error"),
                "runnable playground entry {} produced error diagnostics:\n{}",
                entry.id,
                diagnostics_dump(&output.diagnostics)
            );
            let bytecode = output.bytecode.unwrap_or_else(|| {
                panic!(
                    "runnable playground entry {} did not emit bytecode; diagnostics:\n{}",
                    entry.id,
                    diagnostics_dump(&output.diagnostics)
                )
            });
            let sandbox = run_sandbox(&bytecode, &entry.id);
            let expected_path = playground_dir.join(&entry.expected_path);
            let expected = std::fs::read_to_string(&expected_path).unwrap_or_else(|err| {
                panic!(
                    "failed to read expected output {} for {}: {err}",
                    expected_path.display(),
                    entry.id
                )
            });

            assert_eq!(
                sandbox.status.code(),
                Some(0),
                "{} did not exit cleanly in the sandbox\n{}",
                entry.id,
                describe_output(&sandbox)
            );
            assert_eq!(
                String::from_utf8_lossy(&sandbox.stdout),
                expected,
                "{} sandbox stdout did not match {}\n{}",
                entry.id,
                expected_path.display(),
                describe_output(&sandbox)
            );
        }
        UNSUPPORTED_NATIVE_ONLY => {
            assert!(
                output.bytecode.is_none(),
                "unsupported_native_only playground entry {} unexpectedly emitted bytecode",
                entry.id
            );
            assert!(
                output.diagnostics.iter().any(is_typed_profile_rejection),
                "unsupported_native_only playground entry {} must fail closed with a typed profile diagnostic; got:\n{}",
                entry.id,
                diagnostics_dump(&output.diagnostics)
            );
        }
        other => panic!(
            "manifest entry {} has unsupported capabilities.sandbox {other:?}; expected {RUNNABLE:?} or {UNSUPPORTED_NATIVE_ONLY:?}",
            entry.id
        ),
    }
}

fn load_manifest(playground_dir: &Path) -> Vec<ManifestEntry> {
    let manifest_path = playground_dir.join("manifest.json");
    let manifest = std::fs::read_to_string(&manifest_path).unwrap_or_else(|err| {
        panic!(
            "failed to read playground manifest {}: {err}",
            manifest_path.display()
        )
    });
    serde_json::from_str(&manifest).unwrap_or_else(|err| {
        panic!(
            "failed to parse playground manifest {}: {err}",
            manifest_path.display()
        )
    })
}

fn playground_dir() -> PathBuf {
    repo_root().join("examples").join("playground")
}

fn set_test_hewpath() {
    std::env::set_var("HEW_STD", repo_root().join("std"));
}

fn is_typed_profile_rejection(diagnostic: &Diagnostic) -> bool {
    diagnostic.phase == "profile"
        && !diagnostic.kind.is_empty()
        && (diagnostic.kind == "sandbox_profile_rejected"
            || diagnostic.kind.contains("NATIVE_ONLY")
            || diagnostic.kind.starts_with("reserved_")
            || diagnostic.kind.starts_with("unknown_")
            || diagnostic.kind.ends_with("_rejected"))
}

fn diagnostics_dump(diagnostics: &[Diagnostic]) -> String {
    serde_json::to_string_pretty(diagnostics).expect("diagnostics should serialize")
}

fn run_sandbox(bytecode: &hew_wasm::sandbox::SandboxPackage, id: &str) -> Output {
    let bytecode_json = serde_json::to_string_pretty(bytecode)
        .unwrap_or_else(|err| panic!("failed to serialize bytecode for {id}: {err}"));
    let tempdir = tempfile::tempdir()
        .unwrap_or_else(|err| panic!("failed to create tempdir for {id}: {err}"));
    let bytecode_path = tempdir.path().join("bytecode.json");
    std::fs::write(&bytecode_path, bytecode_json)
        .unwrap_or_else(|err| panic!("failed to write bytecode for {id}: {err}"));

    parity_runner::command()
        .arg(bytecode_path)
        .arg("--seed")
        .arg(HEW_SEED)
        .current_dir(repo_root())
        .env("NO_COLOR", "1")
        .output()
        .unwrap_or_else(|err| panic!("failed to spawn sandbox parity runner for {id}: {err}"))
}

fn repo_root() -> &'static Path {
    static REPO_ROOT: OnceLock<PathBuf> = OnceLock::new();
    REPO_ROOT
        .get_or_init(|| {
            Path::new(env!("CARGO_MANIFEST_DIR"))
                .parent()
                .expect("hew-wasm crate should have a workspace parent")
                .to_path_buf()
        })
        .as_path()
}

fn describe_output(output: &Output) -> String {
    format!(
        "status: {:?}\nstdout:\n{}\nstderr:\n{}",
        output.status.code(),
        String::from_utf8_lossy(&output.stdout),
        String::from_utf8_lossy(&output.stderr)
    )
}
