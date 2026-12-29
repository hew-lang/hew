#!/usr/bin/env python3
"""Run one CI shard of the runtime contract proofs.

A shard checks standalone Make targets, `run.py` features and mutation
features. The `remaining` shard takes every feature that no other shard names,
so a new proof or mutant runs without being listed here.
"""

from concurrent.futures import ThreadPoolExecutor
from pathlib import Path
from queue import SimpleQueue
import argparse
import os
import subprocess
import sys
import tempfile
import time

HERE = Path(__file__).resolve().parent
ROOT = HERE.parents[1]
sys.path.insert(0, str(HERE))
import check_mutations  # noqa: E402
import run  # noqa: E402

STANDALONE_TARGETS = (
    "prove-ready-gate",
    "prove-request-deadline",
    "prove-linear-cleanup",
    "prove-evidence",
)

# Each shard runs in <= 12 minutes on GitHub's 4-vCPU ubuntu-24.04 runners
# while keeping every feature's peak RSS at or below 3 GB.
SHARDS = {
    "vector-1": {
        "kani_shards": [("vector", 1, 2)],
        "models": ["vector"],
    },
    "vector-2": {
        "kani_shards": [("vector", 2, 2)],
    },
    "vector-mutants": {
        "mutations": ["vector", "vector_width"],
    },
    "faults-exec": {
        "features": [
            "fault_records",
            "restart",
            "executor",
            "reactor",
            "pipeline",
            "periodic",
            "worker_wake",
        ],
        "mutations": [
            "fault_records",
            "fault_loom",
            "restart",
            "failure_properties",
            "executor",
            "executor_loom",
            "reactor_loom",
            "periodic_loom",
            "worker_wake_loom",
        ],
    },
    "channels-standalone": {
        "standalone": list(STANDALONE_TARGETS),
        "features": [
            "channel",
            "wait_slot",
        ],
        "mutations": [
            "channel_loom",
            "wait_slot_loom",
        ],
        "mutation_jobs": 4,
    },
}


def unassigned(every, *keys):
    """The entries of `every` that no shard names under any of `keys`."""
    named = {
        entry[0] if isinstance(entry, tuple) else entry
        for spec in SHARDS.values()
        for key in keys
        for entry in spec.get(key, [])
    }
    return [entry for entry in every if entry not in named]


SHARDS["remaining"] = {
    "features": unassigned(run.FEATURES, "features", "kani_shards"),
    "concurrent": True,
    "mutations": unassigned(
        dict.fromkeys(m[1] for m in check_mutations.MUTATIONS), "mutations"
    ),
}


def run_step(label, cmd):
    start = time.monotonic()
    print(f"==> {label}", flush=True)
    result = subprocess.run(cmd, cwd=ROOT)
    elapsed = time.monotonic() - start
    if result.returncode != 0:
        return f"{label} failed with exit status {result.returncode} ({elapsed:.1f}s)"
    print(f"<== {label} passed ({elapsed:.1f}s)", flush=True)
    return None


def run_mutations(features, jobs_override=None):
    start = time.monotonic()
    anchor_check = subprocess.run(
        [sys.executable, str(HERE / "check_mutations.py"), "--anchors-only"],
        cwd=ROOT,
    )
    if anchor_check.returncode != 0:
        return f"mutation anchor check failed (exit {anchor_check.returncode})"

    feature_set = set(features)
    mutations = [m for m in check_mutations.MUTATIONS if m[1] in feature_set]
    if not mutations:
        return f"no mutations selected for {sorted(feature_set)}"

    default_jobs = min(4, max(1, (os.cpu_count() or 1) // 2))
    jobs = min(jobs_override or default_jobs, len(mutations))
    logs = check_mutations.PROOFS / "target/proof-logs"
    logs.mkdir(parents=True, exist_ok=True)
    print(
        f"==> Mutations for {sorted(feature_set)} ({len(mutations)} defects, jobs={jobs})",
        flush=True,
    )
    with tempfile.TemporaryDirectory(prefix="hew-protocol-mutants-") as directory:
        trees = SimpleQueue()
        for number in range(jobs):
            trees.put(check_mutations.Tree(Path(directory) / str(number)))

        def attempt(mutation):
            tree = trees.get()
            try:
                defect = tree.undetected(logs, *mutation)
            finally:
                trees.put(tree)
            if defect:
                print(defect, flush=True)
            return defect

        with ThreadPoolExecutor(jobs) as pool:
            results = pool.map(attempt, mutations)
            undetected = [defect for defect in results if defect]

    elapsed = time.monotonic() - start
    if undetected:
        return (
            f"{len(undetected)} of {len(mutations)} defects were not rejected ({elapsed:.1f}s):\n"
            + "\n".join(undetected)
        )
    print(
        f"Rejected all {len(mutations)} implementation defects ({elapsed:.1f}s)",
        flush=True,
    )
    return None


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("shard", choices=SHARDS)
    args = parser.parse_args()
    spec = SHARDS[args.shard]
    failures = []

    def record(failure):
        if failure:
            failures.append(failure)
            print(f"FAILED {failure}", flush=True)

    for target in spec.get("standalone", []):
        record(run_step(f"make {target}", ["make", target]))

    for feature, index, total in spec.get("kani_shards", []):
        cmd = [
            sys.executable,
            str(HERE / "run.py"),
            "--harness-shard",
            f"{index}/{total}",
        ]
        if feature not in spec.get("models", []):
            cmd.append("--skip-models")
        cmd.append(feature)
        record(run_step(f"run.py {feature} ({index}/{total})", cmd))

    if spec.get("features"):
        cmd = [sys.executable, str(HERE / "run.py")]
        if spec.get("concurrent"):
            cmd.append("--concurrent")
        cmd.extend(spec["features"])
        record(run_step(f"run.py {' '.join(spec['features'])}", cmd))

    if spec.get("mutations"):
        record(
            run_mutations(spec["mutations"], jobs_override=spec.get("mutation_jobs"))
        )

    if failures:
        raise SystemExit(
            f"\n{len(failures)} step(s) failed in shard {args.shard}:\n"
            + "\n".join(failures)
        )


if __name__ == "__main__":
    main()
