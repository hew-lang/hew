#!/usr/bin/env python3
"""Balance Linux PR jobs by median elapsed time. Inventory comes from the runners.

To refresh from green runs, for each run ID save gh run view ID --json jobs
as ID.json and gh api repos/hew-lang/hew/actions/runs/ID/logs as ID.zip.
Run python3 scripts/ci-shards.py refresh path/to/ID.json ... . Use the complete
job logs because Actions sometimes omits individual step logs. For runs
predating acceptance timings, append --timings FILE ... with core-acceptance
logs from HEW_ACCEPTANCE_TIMINGS=1 runs covering run, check and reject.
"""

import argparse
import json
import math
import re
import sys
import zipfile
from collections import Counter, defaultdict
from datetime import datetime
from pathlib import Path
from statistics import median

WEIGHTS = Path(__file__).with_name("ci-shards.json")
WASI = "hew-cli::wasi_run_e2e"
LSP = "hew-cli::lsp_protocol"
SUITE = "hew-cli::suite"
# Each nextest runner spends about three minutes on setup.
SHARD_SECONDS = 300
MAX_SHARDS = 8
PASS = re.compile(r"PASS\s+\[\s*([\d.]+)s\] \( *\d+/\d+\) (\S+) (.+)")


def unit(binary, test):
    # The two large independent workloads can fan out. Other binaries, and
    # the files of the hew-cli suite, stay together: some share compiled
    # fixtures.
    if binary in (WASI, LSP):
        return f"{binary} {test}"
    if binary == SUITE:
        return f"{binary} {test.partition('::')[0]}::"
    return binary


def workload(key):
    # Spread each class before adding the next: a change to compiler speed
    # or prebuilt modules should affect all legs about equally.
    if key.startswith(LSP + " "):
        return 0  # nextest reserves all test threads
    if key.startswith(WASI + " "):
        return 3 if "::host_" in key else 4
    if key.startswith("hew-cli::"):
        return 2
    return 1


def duration(step):
    return (
        datetime.fromisoformat(step["completedAt"])
        - datetime.fromisoformat(step["startedAt"])
    ).total_seconds()


def record_cases(samples, data):
    for case, kind, seconds in re.findall(
        r"TIME (\S+) (run|check|reject) ([\d.]+)s", data
    ):
        samples[f"kind {kind}"].append(float(seconds))
        samples[f"case {case}"].append(float(seconds))


def refresh(files, timings):
    samples = defaultdict(list)
    for path in timings:
        record_cases(samples, path.read_text())
    for path in files:
        totals = Counter()
        with zipfile.ZipFile(path.with_suffix(".zip")) as logs:
            for name in logs.namelist():
                if re.match(r"^\d+_Core acceptance ", name):
                    record_cases(samples, logs.read(name).decode())
                if not re.match(r"^\d+_Workspace nextest ", name):
                    continue
                data = logs.read(name).decode().split("tests run:", 1)[0]
                data = re.sub(r"\x1b\[[\d;]*m", "", data)
                for seconds, binary, test in PASS.findall(data):
                    totals[unit(binary, test)] += float(seconds)
        for key, seconds in totals.items():
            samples[key].append(seconds)
        acceptance_seconds = 0
        for job in json.loads(path.read_text())["jobs"]:
            match = re.match(
                r"(Core acceptance and integrations|Workspace nextest) \((\d+)/",
                job["name"],
            )
            if not match:
                continue
            group = "acceptance" if match[1].startswith("Core") else "nextest"
            # Reserve the time for the other gates on this runner. Common
            # setup and the Rust build do not affect assignment.
            extra = sum(
                duration(s)
                for s in job["steps"]
                if s["conclusion"] == "success"
                and s["name"].startswith("Run ")
                and not s["name"].startswith(
                    ("Run core acceptance", "Run workspace", "Run .", "Run actions/")
                )
            )
            if extra:
                samples[f"{group} {match[2]}"].append(extra)
            if group == "acceptance":
                step = next(
                    s
                    for s in job["steps"]
                    if s["name"] == "Run core acceptance partition"
                )
                acceptance_seconds += duration(step)
        samples["acceptance total"].append(acceptance_seconds)
    weights = {key: round(median(values), 2) for key, values in samples.items()}
    # Keep individual weights only for unusually costly acceptance cases.
    # The other cases use the measured median for their kind.
    weights = {
        key: value
        for key, value in weights.items()
        if not key.startswith("case ") or value > 2 * weights["kind run"]
    }
    WEIGHTS.write_text(json.dumps(weights, sort_keys=True, indent=2) + "\n")


def balance(costs, loads, category=lambda _: 0):
    """Longest processing time first, with stable ties on case ID and shard."""
    assignments = {}
    idle = set(range(len(loads)))
    for done, key in enumerate(sorted(costs, key=lambda k: (category(k), -costs[k], k))):
        # An empty selection would run everything, so the last units go to the
        # runners that other gates have kept from getting one.
        runners = idle if len(costs) - done <= len(idle) else range(len(loads))
        index = min(sorted(runners), key=loads.__getitem__)
        idle.discard(index)
        loads[index] += costs[key]
        assignments[key] = index
    print(
        "Estimated seconds including integrations:",
        *(round(t) for t in loads),
        file=sys.stderr,
    )
    return assignments


def nextest_costs(inventory, weights):
    groups = Counter()
    listed = Counter()
    for binary, suite in inventory["rust-suites"].items():
        for test, case in suite["testcases"].items():
            if case["ignored"]:
                continue
            listed[unit(binary, test)] += 1
            if case["filter-match"]["status"] == "matches":
                groups[unit(binary, test)] += 1
    # Four test threads per runner. New binaries initially get the mean
    # per-test cost. Membership never depends on recorded timings.
    # A plan that takes part of a binary pays for that part.
    weights = {
        key: weights[key] * count / listed[key]
        for key, count in groups.items()
        if key in weights
    }
    mean = sum(weights.values()) / max(1, groups.total())
    # A positive cost gives every runner a unit before any gets a second.
    return {
        key: max(0.01, weights.get(key, mean * count))
        / (1 if workload(key) == 0 else 4)
        for key, count in groups.items()
    }


def nextest_shards(costs):
    """Shard numbers for the job matrix: enough to finish in SHARD_SECONDS."""
    needed = math.ceil(sum(costs.values()) / SHARD_SECONDS)
    # No runner may be left without a test. A plan can hold only tests of
    # another platform, and then there is nothing to run here.
    return list(range(1, min(needed, MAX_SHARDS, len(costs)) + 1))


def filterset(assignment, shard):
    terms = []
    by_binary = defaultdict(list)
    for key, index in assignment.items():
        if index != shard:
            continue
        binary, _, test = key.partition(" ")
        if test.endswith("::"):
            by_binary[binary].append(f"test(/^{test}/)")
        elif test:
            by_binary[binary].append(f"test(={test})")
        else:
            terms.append(f"binary_id(={binary})")
    for binary, tests in by_binary.items():
        terms.append(f"(binary_id(={binary}) & ({' | '.join(tests)}))")
    return " | ".join(terms)


def acceptance(rows, weights, loads):
    # --list emits each execution. Charge a case once for the full O0/O2
    # pair and all its worker counts. Scale relative costs to hosted time.
    costs = {}
    for line in rows.splitlines():
        if line.startswith("ROW "):
            _, case, profile, *_ = line.split()
            kind = (
                "run"
                if profile.startswith("profile=")
                else profile.removeprefix("kind=")
            )
            costs[case] = weights.get(f"case {case}", weights[f"kind {kind}"])
    # Additional runners divide the measured work, they do not add cases.
    scale = weights["acceptance total"] / sum(costs.values())
    return balance({key: seconds * scale for key, seconds in costs.items()}, loads)


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    commands = parser.add_subparsers(dest="command", required=True)
    update = commands.add_parser("refresh")
    update.add_argument("jobs", type=Path, nargs="+")
    update.add_argument("--timings", type=Path, nargs="+", default=[])
    for name in ("nextest", "acceptance"):
        cmd = commands.add_parser(name)
        cmd.add_argument("shard", type=int)
        cmd.add_argument("inventory", type=Path)
        cmd.add_argument("--shards", type=int, required=True)
    count = commands.add_parser("nextest-shards")
    count.add_argument("inventory", type=Path)
    args = parser.parse_args()
    if args.command == "refresh":
        refresh(args.jobs, args.timings)
        return
    weights = json.loads(WEIGHTS.read_text())
    if args.command == "nextest-shards":
        costs = nextest_costs(json.loads(args.inventory.read_text()), weights)
        print(json.dumps(nextest_shards(costs)))
        return
    first = 1 if args.command == "nextest" else 0
    index = args.shard - first
    if not 0 <= index < args.shards:
        parser.error(f"invalid {args.command} shard {args.shard} of {args.shards}")
    # Only integrations measured on a leg reserve time. The workflow matrix
    # defines the live shard count even if the recorded run used another size.
    loads = [weights.get(f"{args.command} {i + first}", 0) for i in range(args.shards)]
    if args.command == "nextest":
        costs = nextest_costs(json.loads(args.inventory.read_text()), weights)
        assignment = balance(costs, loads, workload)
        print(filterset(assignment, index))
    else:
        assignment = acceptance(args.inventory.read_text(), weights, loads)
        print(
            " ".join(f"--case {key}" for key, leg in assignment.items() if leg == index)
        )


if __name__ == "__main__":
    main()
