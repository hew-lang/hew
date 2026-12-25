#!/usr/bin/env python3
"""Run one balanced CI shard of the nightly runtime contract proofs.

Every shard validates that the full SHARDS table partitions 100% of:
- standalone Make proof targets in `prove-runtime-checks`;
- `run.py` Kani features, Loom/width models, and the unfiltered `concurrent`
  composition suite;
- `check_mutations.py` mutation features.

Adding a new feature or mutation without assigning it to a shard fails
immediately rather than silently dropping coverage in CI.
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
    "timer-core": {
        "features": [
            "timer",
            "heap",
            "read_slot",
            "root_driver",
            "waker",
            "cancellation",
            "await",
            "supervisor",
            "managed_budget",
            "one_shot",
            "deadline",
            "semaphore",
        ],
        "concurrent": True,
        "mutations": [
            "timer",
            "one_shot",
            "heap",
            "read_slot",
            "root_driver",
            "waker",
            "cancellation",
            "await",
            "supervisor",
            "managed_budget",
            "semaphore",
            "cancellation_delivery",
            "await_race",
            "sleep_teardown",
        ],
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


def validate_shards():
    """Verify SHARDS partitions every proof target, feature, model, and mutant."""
    covered_features = []
    sharded_kani = {}
    extra_models = []
    concurrent_count = 0
    standalone = []
    mutation_features = []

    for shard_name, spec in SHARDS.items():
        for feature in spec.get("features", []):
            covered_features.append(feature)
        for feature, index, total in spec.get("kani_shards", []):
            if feature not in run.KANI:
                raise SystemExit(
                    f"Shard {shard_name}: unknown Kani feature {feature!r}"
                )
            sharded_kani.setdefault(feature, []).append((index, total))
        for feature in spec.get("models", []):
            if feature not in run.MODELS:
                raise SystemExit(
                    f"Shard {shard_name}: unknown model feature {feature!r}"
                )
            extra_models.append(feature)
        if spec.get("concurrent"):
            concurrent_count += 1
        standalone.extend(spec.get("standalone", []))
        mutation_features.extend(spec.get("mutations", []))

    errors = []

    # Check sharded Kani features form complete 1..=N partitions and run models once.
    for feature, slices in sharded_kani.items():
        totals = {total for _, total in slices}
        if len(totals) != 1:
            errors.append(f"sharded feature {feature!r} has mismatched totals {totals}")
            continue
        total = next(iter(totals))
        indices = sorted(index for index, _ in slices)
        if indices != list(range(1, total + 1)):
            errors.append(
                f"sharded feature {feature!r} slices {indices} do not cover 1..={total}"
            )
        if feature in run.MODELS and extra_models.count(feature) != 1:
            errors.append(
                f"sharded feature {feature!r} model must appear once, got {extra_models.count(feature)}"
            )
        if feature in covered_features:
            errors.append(
                f"sharded feature {feature!r} also appears in unsharded features"
            )

    all_covered_features = covered_features + list(sharded_kani.keys())
    if len(all_covered_features) != len(set(all_covered_features)):
        errors.append("duplicate feature assignment across shards")
    missing_features = set(run.FEATURES) - set(all_covered_features)
    unknown_features = set(all_covered_features) - set(run.FEATURES)
    if missing_features:
        errors.append(f"unassigned run.py features: {sorted(missing_features)}")
    if unknown_features:
        errors.append(f"unknown run.py features in shards: {sorted(unknown_features)}")

    if concurrent_count != 1:
        errors.append(
            f"concurrent Loom suite must be assigned to 1 shard, got {concurrent_count}"
        )

    if sorted(standalone) != sorted(STANDALONE_TARGETS) or len(standalone) != len(
        STANDALONE_TARGETS
    ):
        errors.append(
            f"standalone targets {standalone} do not match {list(STANDALONE_TARGETS)}"
        )

    expected_mutation_features = {m[1] for m in check_mutations.MUTATIONS}
    if len(mutation_features) != len(set(mutation_features)):
        errors.append("duplicate mutation feature assignment across shards")
    missing_mut = expected_mutation_features - set(mutation_features)
    unknown_mut = set(mutation_features) - expected_mutation_features
    if missing_mut:
        errors.append(f"unassigned mutation features: {sorted(missing_mut)}")
    if unknown_mut:
        errors.append(f"unknown mutation features in shards: {sorted(unknown_mut)}")

    if errors:
        raise SystemExit(
            "Invalid runtime proof shard partition:\n"
            + "\n".join(f"- {error}" for error in errors)
        )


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
    validate_shards()
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("shard", nargs="?", choices=list(SHARDS))
    parser.add_argument(
        "--check",
        action="store_true",
        help="Validate shard completeness against run.py and check_mutations.py and exit",
    )
    args = parser.parse_args()
    if args.check:
        total_mutants = len(check_mutations.MUTATIONS)
        print(
            f"Shard partition valid: {len(SHARDS)} shards cover "
            f"{len(run.FEATURES)} features, concurrent Loom suite, "
            f"{len(STANDALONE_TARGETS)} standalone targets, and {total_mutants} mutants."
        )
        return
    if not args.shard:
        parser.error("shard name is required unless --check is passed")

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
