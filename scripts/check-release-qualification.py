#!/usr/bin/env python3
"""Check the three runs started by a release branch push before signing its tag."""

import argparse
import json
import re
import subprocess
import sys
import tomllib

LEDGER = "tests/expected-failures.tsv"
PRIMARY = (
    "Release Gate — Identity and dependencies",
    "Release Gate — Sanitizers",
    "Release Gate — Linux aarch64",
)
SECONDARY = (
    "Release Gate — macOS aarch64",
    "Release Gate — Windows x86_64",
    "Release Gate — FreeBSD x86_64",
    "Release Gate — FreeBSD aarch64",
)


def api(path):
    endpoint = f"repos/hew-lang/hew/actions/runs/{path}"
    return json.loads(subprocess.check_output(["gh", "api", endpoint]))


# ci.yml runs this job only for a pull request that changes proven code. The
# nightly formal verification runs the same proofs.
PULL_REQUEST_PROOFS = "Runtime proofs"


def check_run(run_id, sha, workflow, required):
    """Return the run's jobs and what it still lacks."""
    run = api(str(run_id))
    # A dispatch can test a different source from its workflow commit.
    # Only a branch push binds the event SHA to the tested source here.
    if (
        run["path"] != f".github/workflows/{workflow}.yml"
        or run["head_sha"] != sha
        or run["event"] != "push"
        or not run["head_branch"].startswith(("release/", "release-"))
    ):
        raise SystemExit(f"Run {run_id} is not a {workflow} branch push for {sha}")
    print(run["html_url"])
    result = api(f"{run_id}/jobs?filter=latest&per_page=100")
    jobs = result["jobs"]
    if len(jobs) != result["total_count"]:
        raise SystemExit(f"Run {run_id} has an incomplete job list")
    for job in jobs:
        if job["name"] in required or job["name"].startswith("Release Gate — "):
            print(f"  {job['name']}: {job['conclusion'] or job['status']}")
    missing = []
    for name in required:
        matches = [job for job in jobs if job["name"] == name]
        if len(matches) != 1:
            missing.append(
                f"{name} (not started)" if not matches else f"{name} (twice)"
            )
        elif matches[0]["conclusion"] != "success":
            missing.append(f"{name} ({matches[0]['conclusion'] or 'pending'})")
        elif name == "Release Gate — Sanitizers" and not any(
            step["name"] == "Run ASan hard gate" and step["conclusion"] == "success"
            for step in matches[0]["steps"]
        ):
            missing.append(f"{name} (ASan did not run)")
    return jobs, missing


def check_linux(run_id, sha):
    """Accept ci.yml's push run as the Linux x86_64 qualification.

    A push runs the complete suite. A pull request run skips the jobs its plan
    leaves out, so a skipped job means that this run was not a complete one.
    The runtime proofs are the exception: no push runs them.
    """
    required = (
        "Clippy & format",
        "Build tooling and checker tests",
        "Test plan",
        "Build & test (Linux)",
    )
    jobs, missing = check_run(run_id, sha, "ci", required)
    for job in jobs:
        # A test report is a check, not a job. GitHub can list the report of
        # another run of this commit here. The job that writes this run's report
        # is required, and it fails when a test does.
        if re.fullmatch(r"https://github\.com/hew-lang/hew/runs/\d+", job["html_url"]):
            continue
        if job["name"] == PULL_REQUEST_PROOFS and job["conclusion"] == "skipped":
            continue
        if job["name"] not in required and job["conclusion"] != "success":
            missing.append(f"{job['name']} ({job['conclusion'] or 'pending'})")
    # The suites accept the failures listed for their platform.
    for line in ledger(sha).splitlines():
        row = line.split("\t")
        if line.strip() and not line.startswith("#"):
            if {"*", "linux"} & set(row[1].split(",")):
                missing.append(f"{row[2]} (expected to fail in {LEDGER})")
    return missing


def ledger(sha):
    return subprocess.check_output(["git", "show", f"{sha}:{LEDGER}"], text=True)


def version(sha):
    manifest = subprocess.check_output(["git", "show", f"{sha}:Cargo.toml"], text=True)
    return tomllib.loads(manifest)["workspace"]["package"]["version"]


def gate_jobs(release):
    """A final minor or major release needs every platform."""
    if re.fullmatch(r"\d+\.\d+\.0", release):
        return PRIMARY + SECONDARY
    return PRIMARY


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("sha")
    parser.add_argument("gate", type=int)
    parser.add_argument("dry_run", type=int)
    parser.add_argument("ci", type=int)
    args = parser.parse_args()
    _, gate = check_run(
        args.gate,
        args.sha,
        "release-gate",
        gate_jobs(version(args.sha)),
    )
    _, dry_run = check_run(args.dry_run, args.sha, "release", ("release-assets",))
    missing = gate + dry_run + check_linux(args.ci, args.sha)
    # The last line is the whole answer: other platforms can still be running.
    if missing:
        sys.stdout.flush()
        raise SystemExit(f"not qualified: {', '.join(missing)}")
    print("qualified")


if __name__ == "__main__":
    main()
