#!/usr/bin/env python3
"""Verify production runtime contracts and bounded concurrent compositions.

Every selected check runs. A failing one is named as it fails and again at the
end, so one broken host or harness never hides the next.
"""

from pathlib import Path
import argparse
import os
import signal
import re
import subprocess
import sys
import time

ROOT = Path(__file__).resolve().parent
LOGS = ROOT / "target/proof-logs"

# One wall-clock budget for the whole diagnostic, including Cargo and CBMC.
REPLAY_SECONDS = 30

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
    "wait_slot": library_tests("wait_slot_loom", "loom_"),
}
FEATURES = KANI + sorted((set(MODELS) | LIFECYCLE) - set(KANI))


def command(root, feature, playback=False, exact=()):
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
    if feature in ("timer", "fault_records", "vector") and not playback:
        args += ["--jobs", "3"]
    if exact:
        args.append("--exact")
        for harness in exact:
            args += ["--harness", harness]
    elif feature == "read_slot":
        args += ["--harness", "read_slot_teardown"]
    elif feature in ("vector", "executor", "one_shot"):
        args += ["--harness", feature + "_"]
    if playback:
        args += ["-Z", "concrete-playback", "--concrete-playback", "print"]
    if feature in ("vector", "executor"):
        args += ["--cbmc-args", "--memory-leak-check"]
    return args


def replay(args):
    # Terminating only cargo leaves the solver running with our pipes open.
    with subprocess.Popen(
        args,
        start_new_session=True,
        text=True,
        stdout=subprocess.PIPE,
        stderr=subprocess.PIPE,
    ) as process:
        try:
            stdout, stderr = process.communicate(timeout=REPLAY_SECONDS)
        except subprocess.TimeoutExpired:
            os.killpg(process.pid, signal.SIGKILL)
            stdout, stderr = process.communicate()
            stderr += f"\nConcrete playback timed out after {REPLAY_SECONDS}s.\n"
            return subprocess.CompletedProcess(args, 124, stdout, stderr)
        return subprocess.CompletedProcess(args, process.returncode, stdout, stderr)


def execute(name, args, *, playback=False):
    start = time.monotonic()
    result = (
        replay(args)
        if playback
        else subprocess.run(args, text=True, capture_output=True)
    )
    LOGS.mkdir(parents=True, exist_ok=True)
    log = LOGS / f"{name}.log"
    log.write_text(result.stdout + result.stderr)
    return result, log, time.monotonic() - start


def failing(result):
    """The Kani harnesses, Loom models or tests a failed run names."""
    names = re.findall(
        r"^(?:Verification failed for - (.+)|FAILED (.+)|test (.+) \.\.\. FAILED)$",
        result.stdout,
        re.M,
    )
    return "".join(f" [{''.join(name)}]" for name in names)


def kani_problem(result):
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


def verify_kani(feature):
    result, log, elapsed = execute(feature, command(ROOT, feature))
    problem = kani_problem(result)
    if problem:
        failure = f"Kani {feature}: {problem}; see {log}"
        failed = re.findall(r"^Verification failed for - (.+)$", result.stdout, re.M)
        if not failed:
            return failure
        print(f"{failure}. Replaying {len(failed)} failed harness(es).", flush=True)
        _, replay_log, _ = execute(
            f"{feature}-counterexample",
            command(ROOT, feature, playback=True, exact=failed),
            playback=True,
        )
        return f"{failure} and {replay_log}"
    print(f"Verified {feature} with Kani ({elapsed:.1f}s)", flush=True)
    return None


def verify_model(name, args):
    result, log, elapsed = execute(name, args)
    problem = model_problem(result)
    if problem:
        return f"{name}: {problem}; see {log}"
    print(f"Verified {name} ({elapsed:.1f}s)", flush=True)
    return None


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("features", nargs="*", choices=FEATURES)
    args = parser.parse_args()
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
            record(verify_kani(feature))
        if feature in MODELS:
            record(verify_model(f"{feature}-model", MODELS[feature]))
    if args.features:
        compositions = [(f"{f}-lifecycle", (f,)) for f in selected if f in LIFECYCLE]
    else:
        compositions = [("concurrent", ())]
    for name, selection in compositions:
        record(verify_model(name, binary("loom", "protocols", *selection)))
    if failures:
        raise SystemExit(
            "\n".join([f"{len(failures)} runtime protocol checks failed:"] + failures)
        )


if __name__ == "__main__":
    main()
