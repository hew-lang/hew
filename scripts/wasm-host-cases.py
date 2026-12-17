#!/usr/bin/env python3
"""Build every core-acceptance case that names the `wasi` engine as a side
module and write the case list hew-wasm-host/test/browser.mjs runs."""

import argparse
import json
import os
import subprocess
import sys
import tomllib
from concurrent.futures import ThreadPoolExecutor
from pathlib import Path

ROOT = Path(__file__).resolve().parent.parent
ACCEPTANCE = ROOT / "tests/core-acceptance"


def wasi_cases():
    for manifest in sorted((ACCEPTANCE / "cases").glob("*.toml")):
        with manifest.open("rb") as handle:
            case = tomllib.load(handle)["case"][0]
        if "wasi" in case.get("engines", []):
            yield case


def describe(case, hew, level, out):
    expected = case["expected"]
    if "stdout_file" in expected:
        stdout = (ACCEPTANCE / expected["stdout_file"]).read_text()
    else:
        stdout = expected["stdout"]
    module = out / f"{case['id']}-O{level}.wasm"
    built = subprocess.run(
        [hew, "build", ACCEPTANCE / case["source"], "--opt-level", level,
         "--target", "wasm32-wasi", "--link=dynamic", "-o", module],
        capture_output=True, text=True, check=False,
    )
    if built.returncode:
        return None, f"{case['id']}: build failed\n{built.stderr}"
    entry = {
        "id": f"{case['id']} O{level}",
        "module": str(module),
        "args": [module.name, *case.get("argv", [])],
        # A single-threaded engine runs the driver's virtual clock: the
        # schedule the case names, else first-in first-out.
        "env": {"HEW_DETERMINISTIC": case.get("deterministic") or "schedule=fifo", **case.get("env", {})},
        "stdout": stdout,
        "exit": expected["exit"],
        "timeLimitMs": case["timeout_seconds"] * 1000,
    }
    if "fixtures" in case:
        fixtures = ACCEPTANCE / case["fixtures"]
        entry["files"] = {path.name: str(path) for path in sorted(fixtures.iterdir())}
    return entry, None


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--hew", required=True)
    parser.add_argument("--out", required=True, type=Path)
    parser.add_argument("--levels", default="0,2")
    parser.add_argument("--jobs", type=int, default=os.cpu_count())
    args = parser.parse_args()
    args.out.mkdir(parents=True, exist_ok=True)
    jobs = [(case, level) for level in args.levels.split(",") for case in wasi_cases()]
    with ThreadPoolExecutor(args.jobs) as pool:
        results = list(pool.map(lambda job: describe(job[0], args.hew, job[1], args.out), jobs))
    errors = [error for _, error in results if error]
    for error in errors:
        print(error, file=sys.stderr)
    entries = [entry for entry, _ in results if entry]
    (args.out / "cases.json").write_text(json.dumps(entries))
    print(f"{len(entries)} side modules in {args.out}")
    return 1 if errors else 0


if __name__ == "__main__":
    sys.exit(main())
