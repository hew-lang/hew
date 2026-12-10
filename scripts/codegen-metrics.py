#!/usr/bin/env python3
"""Measure what the compiler emits and how fast it runs at -O0 and -O2.

For every program in the corpus (by default the 57 algorithm programs in
examples/benchmarks/hew), this builds the program at both optimization levels
and records:

* compile time (best of --compile-repeats `hew build` runs),
* emitted LLVM IR size: bytes, defined functions and instructions,
* how many IR parameter/return/call-site/metadata facts are present
  (noalias, nonnull, readonly, lifetime markers, ...),
* run time (best and median of --repeats runs; summaries use the best,
  which is the least noisy figure for these deterministic programs), and
* whether both builds print the same output.

The receipt is JSON. `--compare OLD.json` prints per-metric deltas against an
earlier receipt, so a change can be judged against the same machine's
baseline. Nothing here is a gate: it is a measuring tool.

Usage:
    scripts/codegen-metrics.py --hew build/bin/hew --out out.json
    scripts/codegen-metrics.py --hew build/bin/hew --filter sort --repeats 3
    scripts/codegen-metrics.py --compare old.json new.json
"""

from __future__ import annotations

import argparse
import json
import os
import re
import shutil
import statistics
import subprocess
import sys
import tempfile
import time
from pathlib import Path

ROOT = Path(__file__).resolve().parent.parent
DEFAULT_CORPUS = ROOT / "examples" / "benchmarks" / "hew"
LEVELS = ("0", "2")

# IR facts worth counting. Each key is a regex over the textual module.
FACTS = {
    "noalias": r"\bnoalias\b",
    "nonnull": r"\bnonnull\b",
    "dereferenceable": r"\bdereferenceable(?:_or_null)?\(",
    "align_param": r"\balign \d+ %",
    "noundef": r"\bnoundef\b",
    "readonly": r"\breadonly\b",
    "writeonly": r"\bwriteonly\b",
    "captures_none": r"\bcaptures\(none\)",
    "memory_attr": r"\bmemory\(",
    "nounwind": r"\bnounwind\b",
    "willreturn": r"\bwillreturn\b",
    "nofree": r"\bnofree\b",
    "lifetime": r"@llvm\.lifetime\.(?:start|end)",
    "invariant_load": r"!invariant\.load",
    "tbaa": r"!tbaa",
    "alias_scope": r"!(?:alias\.scope|noalias) ",
    "range": r"(?:!range|\brange\()",
    "nonnull_md": r"!nonnull",
    "dbg_record": r"#dbg_",
}

DEFINE_RE = re.compile(r"^define ", re.MULTILINE)
# An instruction is an indented line inside a function body that is not a
# label, comment or debug record.
INSTR_RE = re.compile(r"^  (?!#dbg_)\S", re.MULTILINE)


def ir_stats(text: str) -> dict:
    stats = {
        "ir_bytes": len(text.encode()),
        "functions": len(DEFINE_RE.findall(text)),
        "instructions": len(INSTR_RE.findall(text)),
    }
    for name, pattern in FACTS.items():
        stats[f"fact_{name}"] = len(re.findall(pattern, text))
    return stats


def run(
    cmd: list[str], timeout: float, env: dict | None = None
) -> tuple[int, str, str, float]:
    start = time.perf_counter()
    proc = subprocess.run(
        cmd, capture_output=True, text=True, timeout=timeout, env=env, check=False
    )
    return proc.returncode, proc.stdout, proc.stderr, time.perf_counter() - start


def measure(
    hew: str, src: Path, level: str, work: Path, args: argparse.Namespace
) -> dict:
    exe = work / f"{src.stem}-O{level}"
    # `--emit-llvm` writes the IR beside the output, with its extension.
    ir_exe = work / f"{src.stem}-O{level}-ir"
    ll = ir_exe.with_suffix(".ll")
    env = dict(os.environ)
    env.pop("HEW_OPT_LEVEL", None)
    result: dict = {}

    compile_times = []
    for _ in range(args.compile_repeats):
        code, _, err, secs = run(
            [hew, "build", str(src), "--opt-level", level, "-o", str(exe)], 600, env
        )
        if code != 0:
            return {"error": f"build failed: {err.strip()[-400:]}"}
        compile_times.append(secs)
    result["compile_s"] = min(compile_times)
    result["binary_bytes"] = exe.stat().st_size

    code, _, err, _ = run(
        [
            hew,
            "build",
            str(src),
            "--opt-level",
            level,
            "--emit-llvm",
            "-o",
            str(ir_exe),
        ],
        600,
        env,
    )
    if code != 0:
        return {"error": f"emit-llvm failed: {err.strip()[-400:]}"}
    result.update(ir_stats(ll.read_text(errors="replace")))
    if not args.keep:
        ll.unlink()
        ir_exe.unlink()

    if args.no_run:
        return result
    times = []
    output = None
    for _ in range(args.repeats):
        code, out, err, secs = run([str(exe)], args.run_timeout, env)
        if code != 0:
            return {**result, "error": f"run exited {code}: {err.strip()[-400:]}"}
        output = out
        times.append(secs)
    result["run_s"] = statistics.median(times)
    result["run_min_s"] = min(times)
    result["output"] = output
    return result


def collect(args: argparse.Namespace) -> dict:
    hew = shutil.which(args.hew) or args.hew
    corpus = sorted(Path(args.corpus).glob("*.hew"))
    if args.filter:
        corpus = [p for p in corpus if args.filter in p.stem]
    if not corpus:
        sys.exit(f"no programs under {args.corpus} match")
    version = subprocess.run(
        [hew, "--version"], capture_output=True, text=True, check=False
    ).stdout.strip()
    git = subprocess.run(
        ["git", "-C", str(ROOT), "rev-parse", "--short", "HEAD"],
        capture_output=True,
        text=True,
        check=False,
    ).stdout.strip()
    receipt = {
        "hew": version,
        "commit": git,
        "repeats": args.repeats,
        "levels": args.levels,
        "programs": {},
    }
    work = Path(tempfile.mkdtemp(prefix="hew-codegen-metrics-"))
    try:
        for src in corpus:
            entry = {}
            for level in args.levels:
                entry[f"O{level}"] = measure(hew, src, level, work, args)
            sides = [entry[f"O{level}"] for level in args.levels]
            if len(sides) == 2 and all("output" in side for side in sides):
                entry["outputs_match"] = sides[0]["output"] == sides[1]["output"]
            for side in sides:
                side.pop("output", None)
            receipt["programs"][src.stem] = entry
            print(line(src.stem, entry), flush=True)
    finally:
        if args.keep:
            print(f"artefacts kept in {work}", file=sys.stderr)
        else:
            shutil.rmtree(work, ignore_errors=True)
    receipt["summary"] = summarize(receipt)
    return receipt


def ratio(entry: dict) -> float | None:
    o0, o2 = entry.get("O0", {}), entry.get("O2", {})
    if "run_min_s" in o0 and "run_min_s" in o2 and o2["run_min_s"] > 0:
        return o0["run_min_s"] / o2["run_min_s"]
    return None


def line(name: str, entry: dict) -> str:
    parts = [f"{name:32}"]
    for level in ("O0", "O2"):
        side = entry.get(level)
        if side is None:
            continue
        if "error" in side:
            parts.append(f"{level}: {side['error'][:60]}")
            continue
        run_s = side.get("run_min_s")
        parts.append(
            f"{level} build {side['compile_s']:.2f}s ir {side['ir_bytes'] // 1024}K "
            f"run {run_s:.3f}s"
            if run_s is not None
            else f"{level} build {side['compile_s']:.2f}s"
        )
    r = ratio(entry)
    if r is not None:
        parts.append(f"O0/O2 {r:.2f}x")
    if entry.get("outputs_match") is False:
        parts.append("OUTPUT MISMATCH")
    return "  ".join(parts)


def geomean(values: list[float]) -> float | None:
    values = [v for v in values if v and v > 0]
    if not values:
        return None
    return statistics.geometric_mean(values)


def summarize(receipt: dict) -> dict:
    levels = [f"O{level}" for level in receipt["levels"]]
    programs = [
        e
        for e in receipt["programs"].values()
        if all("error" not in e[level] for level in levels)
    ]
    summary: dict = {
        "programs": len(programs),
        "failed": len(receipt["programs"]) - len(programs),
    }
    summary["mismatches"] = sorted(
        n for n, e in receipt["programs"].items() if e.get("outputs_match") is False
    )
    summary["geomean_O0_over_O2_run"] = geomean([ratio(e) for e in programs])
    for level in levels:
        sides = [e[level] for e in programs]
        summary[f"geomean_{level}_run_s"] = geomean([s.get("run_min_s") for s in sides])
        summary[f"geomean_{level}_compile_s"] = geomean([s["compile_s"] for s in sides])
        for key in ("ir_bytes", "instructions", "functions", "binary_bytes"):
            summary[f"total_{level}_{key}"] = sum(s[key] for s in sides)
        for name in FACTS:
            summary[f"total_{level}_fact_{name}"] = sum(
                s[f"fact_{name}"] for s in sides
            )
    return summary


def pct(old: float, new: float) -> str:
    if not old:
        return "n/a" if not new else "new"
    return f"{(new - old) / old * 100:+.1f}%"


def compare(old_path: str, new_path: str) -> None:
    old = json.loads(Path(old_path).read_text())
    new = json.loads(Path(new_path).read_text())
    # Summaries are recomputed over the programs and levels both receipts
    # measured, so totals compare like with like.
    common = sorted(set(old["programs"]) & set(new["programs"]))
    levels = [
        level
        for level in old.get("levels", LEVELS)
        if level in new.get("levels", LEVELS)
    ]
    for receipt in (old, new):
        receipt["programs"] = {name: receipt["programs"][name] for name in common}
        receipt["levels"] = levels
    os_, ns = summarize(old), summarize(new)
    print(f"old: {old.get('commit')}  new: {new.get('commit')}")
    print(f"{'metric':44} {'old':>14} {'new':>14} {'delta':>8}")
    for key in sorted(set(os_) | set(ns)):
        a, b = os_.get(key), ns.get(key)
        if isinstance(a, list) or isinstance(b, list):
            if a != b:
                print(f"{key:44} {a!s:>14} {b!s:>14}")
            continue
        if a == b:
            continue
        fa = f"{a:.4g}" if isinstance(a, float) else str(a)
        fb = f"{b:.4g}" if isinstance(b, float) else str(b)
        print(f"{key:44} {fa:>14} {fb:>14} {pct(a or 0, b or 0):>8}")
    print()
    print(
        f"{'program':32} {'O0 run':>9} {'O2 run':>9} {'O0 IR':>9} {'O2 IR':>9} {'O0/O2 old':>10} {'new':>7}"
    )
    for name in sorted(new["programs"]):
        a, b = old["programs"][name], new["programs"][name]

        def cell(level: str, key: str, a=a, b=b) -> str:
            before, after = a.get(level, {}).get(key), b.get(level, {}).get(key)
            return "n/a" if before is None or after is None else pct(before, after)

        cells = [
            cell("O0", "run_min_s"),
            cell("O2", "run_min_s"),
            cell("O0", "ir_bytes"),
            cell("O2", "ir_bytes"),
        ]
        ra, rb = ratio(a), ratio(b)
        print(
            f"{name:32} "
            + " ".join(f"{c:>9}" for c in cells)
            + (f" {ra:>10.2f}" if ra else f" {'n/a':>10}")
            + (f" {rb:>7.2f}" if rb else f" {'n/a':>7}")
        )


def main() -> None:
    parser = argparse.ArgumentParser(
        description=__doc__, formatter_class=argparse.RawDescriptionHelpFormatter
    )
    parser.add_argument("--hew", default=str(ROOT / "build" / "bin" / "hew"))
    parser.add_argument("--corpus", default=str(DEFAULT_CORPUS))
    parser.add_argument("--filter", default="")
    parser.add_argument("--levels", nargs="+", choices=LEVELS, default=list(LEVELS))
    parser.add_argument("--repeats", type=int, default=5)
    parser.add_argument("--compile-repeats", type=int, default=1)
    parser.add_argument("--run-timeout", type=float, default=300)
    parser.add_argument(
        "--no-run", action="store_true", help="measure compile time and IR only"
    )
    parser.add_argument(
        "--keep", action="store_true", help="keep binaries and .ll files"
    )
    parser.add_argument("--out", help="write the JSON receipt here")
    parser.add_argument(
        "--compare",
        nargs=2,
        metavar=("OLD", "NEW"),
        help="compare two receipts and exit",
    )
    args = parser.parse_args()
    if args.compare:
        compare(*args.compare)
        return
    receipt = collect(args)
    text = json.dumps(receipt, indent=1, sort_keys=True)
    if args.out:
        Path(args.out).write_text(text + "\n")
    s = receipt["summary"]
    print()
    print(f"programs {s['programs']} failed {s['failed']} mismatches {s['mismatches']}")
    for key in (
        "geomean_O0_over_O2_run",
        "geomean_O0_run_s",
        "geomean_O2_run_s",
        "geomean_O0_compile_s",
        "geomean_O2_compile_s",
        "total_O0_ir_bytes",
        "total_O2_ir_bytes",
        "total_O0_instructions",
        "total_O2_instructions",
    ):
        value = s.get(key)
        if value is None:
            continue
        print(
            f"{key:28} {value:.4g}" if isinstance(value, float) else f"{key:28} {value}"
        )
    if s["failed"] or s["mismatches"]:
        sys.exit(1)


if __name__ == "__main__":
    main()
