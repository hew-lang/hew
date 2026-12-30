#!/usr/bin/env python3
"""Verify production runtime contracts and bounded concurrent compositions.

Every selected check runs. A failing one is named as it fails and again at the
end, so one broken host or harness never hides the next.
"""

from pathlib import Path
import argparse
import json
import os
import re
import signal
import subprocess
import sys
import tempfile
import threading
import time

ROOT = Path(__file__).resolve().parent
LOGS = ROOT / "target/proof-logs"

# Wall-clock limit for replaying failed harnesses, including Cargo and CBMC.
REPLAY_SECONDS = 120

# Features whose Kani harnesses run.
KANI = [
    "waker",
    "cancellation",
    "await",
    "timer",
    "heap",
    "read_slot",
    "supervisor",
    "managed_budget",
    "root_driver",
    "vector",
    "executor",
    "fault_records",
    "restart",
    "deadline",
    "reactor",
    "pipeline",
    "one_shot",
]
# Loom compositions run through the `protocols` binary.
LIFECYCLE = {"semaphore", "read_slot", "supervisor", "managed_budget"}


def cargo(*args):
    return [
        "cargo",
        *args[:1],
        "--manifest-path",
        str(ROOT / "Cargo.toml"),
        "--locked",
        *args[1:],
    ]


def binary(features, name, *selection):
    return cargo("run", "--features", features, "--bin", name, "--", *selection)


# Features whose harnesses are the library's own tests.
LIBRARY_TESTS = {"failure_properties", "wait_slot_loom"}


def library_tests(features, *selection):
    return cargo("test", "--features", features, "--lib", "--", *selection)


# A further check run when its feature is selected, after its Kani harnesses.
MODELS = {
    "vector": [sys.executable, str(ROOT / "check_vector_widths.py"), "--runtime-only"],
    "executor": binary("executor_loom", "executor"),
    "fault_records": binary("fault_loom", "faults"),
    "restart": library_tests("failure_properties", "failure_properties"),
    "reactor": binary("reactor_loom", "reactor"),
    "channel": binary("channel_loom", "channels"),
    "periodic": binary("periodic_loom", "periodic"),
    "worker_wake": binary("worker_wake_loom", "worker-wake"),
    "turn_wake": binary("turn_wake_loom", "turn-wake"),
    "wait_slot": library_tests("wait_slot_loom", "loom_"),
}
FEATURES = KANI + sorted((set(MODELS) | LIFECYCLE) - set(KANI))


def harness_filter(feature):
    """Return the substring filter applied to Kani harnesses for `feature`, or None."""
    if feature == "read_slot":
        return "read_slot_teardown"
    if feature in ("vector", "executor", "one_shot"):
        return feature + "_"
    return None


def list_harnesses(root, feature):
    """Discover every Kani harness belonging to `feature` in sorted order."""
    with tempfile.TemporaryDirectory(prefix=f"hew-kani-list-{feature}-") as directory:
        args = [
            "cargo",
            "kani",
            "--lib",
            "--manifest-path",
            str(root / "Cargo.toml"),
            "--features",
            feature,
            "list",
            "-Z",
            "stubbing",
            "--format",
            "json",
        ]
        result = subprocess.run(args, cwd=directory, text=True, capture_output=True)
        if result.returncode != 0:
            raise RuntimeError(
                f"cargo kani list failed for {feature} (exit {result.returncode}):\n"
                + result.stdout
                + result.stderr
            )
        listing = json.loads((Path(directory) / "kani-list.json").read_text())
    all_harnesses = [
        name
        for names in listing.get("standard-harnesses", {}).values()
        for name in names
    ]
    needle = harness_filter(feature)
    matched = [h for h in all_harnesses if needle is None or needle in h]
    matched.sort()
    if not matched:
        raise RuntimeError(f"cargo kani list found no harnesses for {feature}")
    return matched


def parse_shard(spec):
    """Parse a 1-based shard specifier `index/total`."""
    match = re.fullmatch(r"(\d+)/(\d+)", spec)
    if not match:
        raise argparse.ArgumentTypeError("expected INDEX/TOTAL (e.g. 1/2)")
    index, total = map(int, match.groups())
    if total < 1 or not (1 <= index <= total):
        raise argparse.ArgumentTypeError("require 1 <= INDEX <= TOTAL")
    return index, total


def command(root, feature, playback=False, harnesses=None):
    args = [
        "cargo",
        "kani",
        "--lib",
        "--manifest-path",
        str(root / "Cargo.toml"),
        "--features",
        feature,
        "--output-format",
        "terse",
        "-Z",
        "stubbing",
        "-Z",
        "unstable-options",
        "--harness-timeout",
        "180s",
    ]
    if harnesses is not None:
        args += ["--exact"]
        for harness in harnesses:
            args += ["--harness", harness]
    else:
        needle = harness_filter(feature)
        if needle is not None:
            args += ["--harness", needle]
    if playback:
        args += ["-Z", "concrete-playback", "--concrete-playback", "print"]
    if feature in ("vector", "executor", "timer"):
        args += ["--cbmc-args", "--memory-leak-check"]
    return args


def kill_group(process):
    """Stop a command and its solvers, which would otherwise outlive Cargo."""
    try:
        os.killpg(process.pid, signal.SIGKILL)
    except ProcessLookupError:
        pass


def execute(name, args, limit=None):
    start = time.monotonic()
    LOGS.mkdir(parents=True, exist_ok=True)
    log = LOGS / f"{name}.log"
    with tempfile.TemporaryFile() as out_f, tempfile.TemporaryFile() as err_f:
        proc = subprocess.Popen(
            args, stdout=out_f, stderr=err_f, start_new_session=limit is not None
        )
        timer = threading.Timer(limit, kill_group, [proc]) if limit else None
        if timer:
            timer.start()
        if hasattr(os, "wait4"):
            try:
                _, status, rusage = os.wait4(proc.pid, 0)
            finally:
                if timer:
                    timer.cancel()
            returncode = os.waitstatus_to_exitcode(status)
            # ru_maxrss is KiB on Linux and bytes on macOS.
            peak_kib = (
                rusage.ru_maxrss // 1024
                if sys.platform == "darwin"
                else rusage.ru_maxrss
            )
        else:
            try:
                returncode = proc.wait()
            finally:
                if timer:
                    timer.cancel()
            peak_kib = None
        out_f.seek(0)
        err_f.seek(0)
        stdout = out_f.read().decode("utf-8", errors="replace")
        stderr = err_f.read().decode("utf-8", errors="replace")
    result = subprocess.CompletedProcess(args, returncode, stdout, stderr)
    log.write_text(stdout + stderr)
    return result, log, time.monotonic() - start, peak_kib


def format_metrics(elapsed, peak_kib):
    if peak_kib is None:
        return f"{elapsed:.1f}s"
    return f"{elapsed:.1f}s, peak RSS {peak_kib / 1024:.0f} MiB"


def failing(result):
    """The Kani harnesses, Loom models or tests a failed run names."""
    names = re.findall(
        r"^(?:Verification failed for - (.+)|FAILED (.+)|test (.+) \.\.\. FAILED)$",
        result.stdout,
        re.M,
    )
    return "".join(f" [{''.join(name)}]" for name in names)


def kani_problem(result, expected_total=None):
    """Why a Kani run is not a complete, non-vacuous pass, or None."""
    if result.returncode != 0:
        return f"exit status {result.returncode}{failing(result)}"
    summary = re.search(
        r"Complete - (\d+) successfully verified harnesses, (\d+) failures, (\d+) total\.",
        result.stdout,
    )
    if not summary:
        return "no verification summary"
    verified, failures, total = map(int, summary.groups())
    if total == 0 or failures or verified != total:
        return f"{verified} of {total} harnesses verified"
    if expected_total is not None and total != expected_total:
        return f"verified {total} harnesses, expected {expected_total}"
    for reached, declared in re.findall(
        r"(\d+) of (\d+) cover properties satisfied", result.stdout
    ):
        if reached != declared:
            return f"only {reached} of {declared} cover properties reached"
    return None


def model_problem(result):
    """Why a Loom binary or filtered test run did not pass, or None."""
    if result.returncode != 0:
        return f"exit status {result.returncode}{failing(result)}"
    ran = [int(n) for n in re.findall(r"^running (\d+) tests?$", result.stdout, re.M)]
    if ran and sum(ran) == 0:
        return "the test filter selected nothing"
    return None


def verify_kani(feature, harness_shard=None):
    harnesses = None
    label = feature
    log_name = feature
    if harness_shard is not None:
        index, total = harness_shard
        all_harnesses = list_harnesses(ROOT, feature)
        harnesses = [h for i, h in enumerate(all_harnesses) if i % total == index - 1]
        if not harnesses:
            return f"Kani {feature} shard {index}/{total}: selected no harnesses"
        label = f"{feature} (shard {index}/{total}, {len(harnesses)}/{len(all_harnesses)} harnesses)"
        log_name = f"{feature}-shard-{index}-of-{total}"
    expected_total = len(harnesses) if harnesses is not None else None
    result, log, elapsed, peak_kib = execute(
        log_name, command(ROOT, feature, harnesses=harnesses)
    )
    problem = kani_problem(result, expected_total=expected_total)
    if problem:
        failure = f"Kani {label}: {problem}; see {log}"
        failed = re.findall(r"^Verification failed for - (.+)$", result.stdout, re.M)
        if not failed:
            return failure
        _, replay_log, elapsed, _ = execute(
            f"{log_name}-counterexample",
            command(ROOT, feature, playback=True, harnesses=failed),
            limit=REPLAY_SECONDS,
        )
        stopped = " (replay stopped at its limit)" if elapsed >= REPLAY_SECONDS else ""
        return f"{failure} and {replay_log}{stopped}"
    print(
        f"Verified {label} with Kani ({format_metrics(elapsed, peak_kib)})", flush=True
    )
    return None


def verify_model(name, args):
    result, log, elapsed, peak_kib = execute(name, args)
    problem = model_problem(result)
    if problem:
        return f"{name}: {problem}; see {log}"
    print(f"Verified {name} ({format_metrics(elapsed, peak_kib)})", flush=True)
    return None


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("features", nargs="*", choices=FEATURES)
    parser.add_argument(
        "--harness-shard",
        type=parse_shard,
        help="Verify only slice INDEX/TOTAL of a single selected Kani feature",
    )
    parser.add_argument(
        "--skip-models",
        action="store_true",
        help="Skip Loom/model checks and lifecycle compositions for selected features",
    )
    parser.add_argument(
        "--concurrent",
        action="store_true",
        help="Run the complete unfiltered concurrent + lifecycle Loom suite",
    )
    args = parser.parse_args()
    if args.harness_shard and (len(args.features) != 1 or args.features[0] not in KANI):
        parser.error("--harness-shard requires exactly one Kani feature")
    selected = args.features or FEATURES
    if any(feature in KANI for feature in selected):
        version = subprocess.check_output(
            ["cargo", "kani", "--version"], text=True
        ).splitlines()[0]
        if "0.68.0" not in version:
            raise SystemExit(
                "Kani 0.68.0 is required; see proofs/ready_gate/README.md#running"
            )
    failures = []

    def record(failure):
        if failure:
            failures.append(failure)
            print(f"FAILED {failure}", flush=True)

    for feature in selected:
        if feature in KANI:
            record(verify_kani(feature, harness_shard=args.harness_shard))
        if not args.skip_models and feature in MODELS:
            record(verify_model(f"{feature}-model", MODELS[feature]))
    if args.concurrent or not args.features:
        compositions = [("concurrent", ())]
    elif args.skip_models:
        compositions = []
    else:
        compositions = [(f"{f}-lifecycle", (f,)) for f in selected if f in LIFECYCLE]
    for name, selection in compositions:
        record(verify_model(name, binary("loom", "protocols", *selection)))
    if failures:
        raise SystemExit(
            "\n".join([f"{len(failures)} runtime protocol checks failed:"] + failures)
        )


if __name__ == "__main__":
    main()
