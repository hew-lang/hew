#!/usr/bin/env python3
"""Demand counterexamples for realistic scheduling regressions."""

from pathlib import Path
import argparse
import subprocess
import sys
import tempfile

ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "proofs"))
import anchors  # noqa: E402

SOURCE = ROOT / "runtime/hew-runtime/src/ready_state.rs"
PROOF = Path(__file__).with_name("ReadyGate.lean")
HARNESS = Path(__file__).with_name("check.rs")


survivors = []


def survived(name, output):
    print(output)
    print(f"SURVIVED {name}", flush=True)
    survivors.append(name)


def expect_counterexample(folder, name):
    result = subprocess.run(
        [
            "kani",
            str(folder / "check.rs"),
            "--harness",
            "production_refines_lean_rules_for_all_valid_states",
            "--output-format",
            "terse",
            "-Z",
            "concrete-playback",
            "--concrete-playback",
            "print",
        ],
        text=True,
        capture_output=True,
    )
    # Demand a named contract assertion and a concrete input, not just any
    # nonzero exit (which could be a compiler, solver, or unwinding failure).
    if (
        result.returncode != 1
        or 'Failed Checks: "ready gate:' not in result.stdout
        or "kani::concrete_playback_run" not in result.stdout
        or "VERIFICATION:- FAILED" not in result.stdout
    ):
        survived(name, result.stdout + result.stderr)
    else:
        print(f"Kani rejected {name} with a concrete counterexample", flush=True)


def expect_failed_proof(candidate, name):
    result = subprocess.run(
        ["lean", "-DwarningAsError=true", str(candidate)],
        text=True,
        capture_output=True,
        cwd=PROOF.resolve().parent,
    )
    if result.returncode != 1 or not any(
        text in result.stdout for text in ("tactic 'decide'", "unsolved goals")
    ):
        survived(name, result.stdout + result.stderr)
    else:
        print(f"Lean rejected {name}", flush=True)


RUNTIME_DEFECTS = [
    ("lost notification", "RUNNING => NOTIFIED,", "RUNNING => RUNNING,"),
    (
        "duplicate poll admission",
        "compare_exchange(QUEUED, RUNNING,",
        "compare_exchange(QUEUED, QUEUED,",
    ),
    (
        "poll while frozen",
        "compare_exchange(QUEUED, RUNNING,",
        "compare_exchange(if self.0.load(Ordering::Acquire) == 9 { 9 } else { QUEUED }, RUNNING,",
    ),
    (
        "completed work restarts",
        "QUEUED | NOTIFIED | COMPLETE => return false,",
        "COMPLETE => QUEUED, QUEUED | NOTIFIED => return false,",
    ),
]
PROOF_DEFECTS = [
    (
        "discarding readiness during a poll",
        ".running => .notified",
        ".running => .idle",
    ),
    (
        "admitting frozen work",
        "s.phase == .queued && !s.frozen",
        "s.phase == .queued",
    ),
]


def main():
    anchors.parse(
        argparse.ArgumentParser(description=__doc__),
        [(name, SOURCE, before) for name, before, _ in RUNTIME_DEFECTS]
        + [(name, PROOF, before) for name, before, _ in PROOF_DEFECTS],
    )
    runtime = SOURCE.read_text()
    with tempfile.TemporaryDirectory(prefix="hew-ready-gate-mutants-") as directory:
        folder = Path(directory)
        (folder / "expected.rs").write_text(PROOF.with_name("expected.rs").read_text())
        (folder / "check.rs").write_text(
            HARNESS.read_text().replace(
                "../../runtime/hew-runtime/src/ready_state.rs", "ready_state.rs"
            )
        )
        for name, before, after in RUNTIME_DEFECTS:
            (folder / "ready_state.rs").write_text(runtime.replace(before, after, 1))
            expect_counterexample(folder, name)

        # A verifier that silently drops all states must fail, rather than prove
        # the runtime correct under an impossible input assumption.
        (folder / "ready_state.rs").write_text(runtime)
        (folder / "expected.rs").write_text(
            "pub(super) const TABLE: [[u8; 6]; 16] = [[0; 6]; 16];\n"
            "pub(super) const QUIESCENT: [bool; 16] = [false; 16];\n"
        )
        expect_counterexample(folder, "an oracle that silently drops every state")

        proof = PROOF.read_text()
        for name, before, after in PROOF_DEFECTS:
            candidate = folder / "Broken.lean"
            candidate.write_text(proof.replace(before, after, 1))
            expect_failed_proof(candidate, name)

    if survivors:
        raise SystemExit("\n".join(["Scheduling defects survived:"] + survivors))


if __name__ == "__main__":
    main()
