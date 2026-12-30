#!/usr/bin/env python3
"""Where compile time goes, over a fixed sample of the acceptance programs.

    tests/perf/compile-phases.py HEW [HEW...] [--every N] [--level 0|2|check]

Compiles every Nth program one at a time with each compiler and prints the
mean time of each phase, the CPU time of the whole command and of what it
started, such as the linker. The compilers take turns on each program, so a
busy machine affects them alike.
"""

import argparse
import collections
import os
import pathlib
import re
import subprocess
import sys
import tempfile

ROOT = pathlib.Path(__file__).resolve().parents[2]
PHASE = re.compile(r"^hew measure: (.+) ([0-9.]+) ms$", re.M)


def compile_once(hew, program, level, out):
    command = (
        [hew, "check", program]
        if level == "check"
        else [hew, "tool", "compile", "--emit-dir", out, "--opt-level", level, program]
    )
    environment = dict(os.environ, HEW_MEASURE_TIMINGS="1")
    log = pathlib.Path(out, "log")
    with log.open("w") as stream:
        started = os.times()
        process = subprocess.run(
            command,
            cwd=ROOT,
            env=environment,
            stdout=subprocess.DEVNULL,
            stderr=stream,
            timeout=600,
        )
        ended = os.times()
    phases = collections.Counter()
    for name, milliseconds in PHASE.findall(log.read_text()):
        phases[name] += float(milliseconds)
    phases["(wall)"] = (ended.elapsed - started.elapsed) * 1000
    phases["(CPU)"] = 1000 * (
        ended.children_user
        + ended.children_system
        - started.children_user
        - started.children_system
    )
    return process.returncode, phases


def main():
    parser = argparse.ArgumentParser(description=__doc__.splitlines()[0])
    parser.add_argument("hew", nargs="+")
    parser.add_argument("--every", type=int, default=40)
    parser.add_argument("--level", choices=("0", "2", "check"), default="0")
    parser.add_argument("--slowest", type=int, default=0)
    options = parser.parse_args()
    cases = sorted((ROOT / "tests/core-acceptance/cases").glob("*.hew"))
    programs = [p for p in cases if "fn main" in p.read_text()][:: options.every]
    totals = [collections.Counter() for _ in options.hew]
    rows, measured = [], 0
    with tempfile.TemporaryDirectory() as out:
        for program in programs:
            runs = [
                compile_once(
                    os.path.abspath(hew),
                    str(program.relative_to(ROOT)),
                    options.level,
                    out,
                )
                for hew in options.hew
            ]
            if any(code for code, _ in runs):
                continue
            measured += 1
            rows.append((runs[0][1]["(CPU)"], program.name))
            for total, (_, phases) in zip(totals, runs):
                total.update(phases)
    if not measured:
        sys.exit("no program compiled")
    print(f"{measured} programs, level {options.level}, mean ms")
    names = list(dict.fromkeys(name for total in totals for name in total))
    for name in names:
        values = [total[name] / measured for total in totals]
        ratio = (
            f"  {values[0] / values[-1]:5.2f}x"
            if len(values) > 1 and values[-1]
            else ""
        )
        print(f"{name:22}" + "".join(f"{value:10.1f}" for value in values) + ratio)
    for cpu, name in sorted(rows, reverse=True)[: options.slowest]:
        print(f"  {cpu:8.0f} ms CPU  {name}")


if __name__ == "__main__":
    main()
