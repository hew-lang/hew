#!/usr/bin/env python3
"""Check the three runs started by a release branch push before signing its tag."""

import argparse
import json
import subprocess

LEDGER = "tests/expected-failures.tsv"


def api(path):
    endpoint = f"repos/hew-lang/hew/actions/runs/{path}"
    return json.loads(subprocess.check_output(["gh", "api", endpoint]))


def check_run(run_id, sha, workflow, required):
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
    for name in required:
        matches = [job for job in jobs if job["name"] == name]
        if len(matches) != 1 or matches[0]["conclusion"] != "success":
            raise SystemExit(f"Run {run_id} needs a successful {name} job")
        if name == "Release Gate — Sanitizers" and not any(
            step["name"] == "Run ASan hard gate" and step["conclusion"] == "success"
            for step in matches[0]["steps"]
        ):
            raise SystemExit(f"Run {run_id} lacks a successful ASan step")
    return jobs


def check_linux(run_id, sha):
    """Accept ci.yml's push run as the Linux x86_64 qualification.

    A push runs the complete suite. A pull request run skips the jobs its plan
    leaves out, so a skipped job means that this run was not a complete one.
    """
    jobs = check_run(
        run_id,
        sha,
        "ci",
        (
            "Clippy & format",
            "Build tooling and checker tests",
            "Test plan",
            "Build & test (Linux)",
        ),
    )
    for job in jobs:
        if job["conclusion"] != "success":
            state = job["conclusion"] or job["status"]
            raise SystemExit(f"Run {run_id} is not complete: {job['name']} is {state}")
    # The suites accept the failures listed for their platform.
    for line in ledger(sha).splitlines():
        row = line.split("\t")
        if line.strip() and not line.startswith("#"):
            if {"*", "linux"} & set(row[1].split(",")):
                raise SystemExit(f"{LEDGER} expects {row[2]} to fail on Linux x86_64")


def ledger(sha):
    return subprocess.check_output(["git", "show", f"{sha}:{LEDGER}"], text=True)


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("sha")
    parser.add_argument("gate", type=int)
    parser.add_argument("dry_run", type=int)
    parser.add_argument("ci", type=int)
    args = parser.parse_args()
    check_run(
        args.gate,
        args.sha,
        "release-gate",
        (
            "Release Gate — Identity and dependencies",
            "Release Gate — Sanitizers",
            "Release Gate — Linux aarch64",
        ),
    )
    check_run(args.dry_run, args.sha, "release", ("release-assets",))
    check_linux(args.ci, args.sha)


if __name__ == "__main__":
    main()
