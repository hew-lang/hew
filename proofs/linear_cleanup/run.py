#!/usr/bin/env python3
"""Check the linear cleanup model's rules against the compiler and runtimes.

Each accepted case is built and run natively at O0 and O2. Its stdout must
equal the trace in its header, and, independently of that trace, every `new N`
it prints must be followed by exactly one `commit N` or `rollback N`, with
nothing finalized that was not created. Each refused case must be rejected by
`hew check` with the code its header names, and with no other error.

Case headers:

    // Rule: Step.consume, ...     model constructors the case exercises
    // Exit: 0                     expected exit status
    // Order: not fixed            the trace's order and outcomes vary by run;
                                   compare the other lines, and require the
                                   exactly-once property and at least one value
    //> new 1                      one expected stdout line
    // Refused: E_MUST_CONSUME     a refused case's diagnostic code

Every case runs on every engine; each failure is named as it happens and
again at the end, and an empty case set fails.
"""

from concurrent.futures import ThreadPoolExecutor
from pathlib import Path
import argparse
import json
import os
import re
import subprocess
import sys

HERE = Path(__file__).resolve().parent
ROOT = HERE.parents[1]
CASES = HERE / "cases"
LOGS = HERE / "target/conformance"
NATIVE = ["native-O0", "native-O2"]
RUN_TIMEOUT = 60
TRACE = re.compile(r"(new|commit|rollback) (-?\d+)")


class Failed(Exception):
    pass


def header(path):
    """The case's directives, read from its leading comment block."""
    case = {"path": path, "name": path.stem, "rules": [], "stdout": [], "exit": None}
    case["order_fixed"] = True
    case["refused"] = None
    for line in path.read_text().splitlines():
        if not line.startswith("//"):
            break
        if line.startswith("//>"):
            case["stdout"].append(line[4:] if line.startswith("//> ") else line[3:])
        elif m := re.match(r"// Rule: (.+)$", line):
            case["rules"] += [r.strip() for r in m.group(1).split(",")]
        elif m := re.match(r"// Exit: (\d+)$", line):
            case["exit"] = int(m.group(1))
        elif line == "// Order: not fixed":
            case["order_fixed"] = False
        elif m := re.match(r"// Refused: (\S+)$", line):
            case["refused"] = m.group(1)
    return case


def malformed(case, kind):
    """Why a case's header cannot be checked, or None."""
    if not case["rules"] and kind == "accept":
        return "no `// Rule:` line"
    if kind == "accept":
        if case["exit"] is None:
            return "no `// Exit:` line"
        if case["order_fixed"] and not any(
            TRACE.fullmatch(line) for line in case["stdout"]
        ):
            return "the expected trace creates no value"
        if problems := trace_problems(case["stdout"]):
            return "the expected trace is itself wrong: " + "; ".join(problems)
    elif not case["refused"]:
        return "no `// Refused:` line"
    return None


def trace_problems(lines):
    """Each way the printed trace breaks exactly-once finalization."""
    live = set()
    problems = []
    for number, line in enumerate(lines, 1):
        m = TRACE.fullmatch(line)
        if not m:
            continue
        kind, ident = m.group(1), int(m.group(2))
        if kind == "new":
            if ident in live:
                problems.append(f"line {number}: new {ident} while {ident} is live")
            live.add(ident)
        elif ident in live:
            live.remove(ident)
        else:
            problems.append(
                f"line {number}: {kind} {ident} finalizes no live value"
                " (finalized twice, or never created)"
            )
    problems += [f"new {ident} never finalized" for ident in sorted(live)]
    return problems


def log(name, text):
    (LOGS / f"{name}.log").write_text(text)
    return LOGS / f"{name}.log"


def build_native(hew, case, engine):
    """Build one case at the engine's optimization level; the binary, or why not."""
    binary = LOGS / f"{case['name']}-{engine}"
    build = subprocess.run(
        [
            str(hew),
            "build",
            str(case["path"]),
            "--opt-level",
            engine[-1],
            "-o",
            str(binary),
        ],
        cwd=ROOT,
        text=True,
        capture_output=True,
    )
    if build.returncode:
        where = log(f"{case['name']}-{engine}-build", build.stdout + build.stderr)
        return Failed(f"build failed ({build.returncode}); see {where}")
    return binary


def run_native(case, engine, binary):
    try:
        result = subprocess.run(
            [str(binary)], cwd=LOGS, text=True, capture_output=True, timeout=RUN_TIMEOUT
        )
    except subprocess.TimeoutExpired as expired:
        out = expired.stdout or b""
        where = log(f"{case['name']}-{engine}", out.decode(errors="replace"))
        raise Failed(f"timed out after {RUN_TIMEOUT}s; see {where}")
    log(f"{case['name']}-{engine}", result.stdout + "\n--- stderr\n" + result.stderr)
    return result.stdout, result.returncode


def check_run(case, stdout, code):
    """Why a run's output disagrees with its case, or None."""
    lines = stdout.splitlines()
    problems = []
    if case["order_fixed"]:
        if lines != case["stdout"]:
            problems.append(f"stdout {lines!r}, expected {case['stdout']!r}")
    else:
        rest = [line for line in lines if not TRACE.fullmatch(line)]
        if rest != case["stdout"]:
            problems.append(f"untraced stdout {rest!r}, expected {case['stdout']!r}")
        if not any(TRACE.fullmatch(line) for line in lines):
            problems.append("the run created no value")
    if code != case["exit"]:
        problems.append(f"exit {code}, expected {case['exit']}")
    problems += trace_problems(lines)
    return "; ".join(problems) or None


def refusal_problem(codes, expected):
    if not codes:
        return "accepted"
    if expected not in codes:
        return f"refused with {sorted(set(codes))}, expected {expected}"
    if others := sorted(set(codes) - {expected}):
        return f"refused with {expected} and also {others}"
    return None


def check_refused_native(hew, case):
    result = subprocess.run(
        [str(hew), "check", "--format", "json", str(case["path"])],
        cwd=ROOT,
        text=True,
        capture_output=True,
    )
    where = log(f"{case['name']}-check", result.stdout + result.stderr)
    try:
        diagnostics = json.loads(result.stdout or "[]")
    except json.JSONDecodeError:
        raise Failed(f"unreadable diagnostics; see {where}")
    codes = [d.get("code") for d in diagnostics if d.get("severity") == "error"]
    if not codes:
        why = "accepted" if result.returncode == 0 else "no error diagnostic"
        raise Failed(f"{why} (exit {result.returncode}); see {where}")
    if problem := refusal_problem(codes, case["refused"]):
        raise Failed(f"{problem}; see {where}")


def default_compiler():
    output = subprocess.check_output(
        [
            sys.executable,
            str(ROOT / "scripts/cargo-output-dir.py"),
            "--profile",
            "debug",
        ],
        cwd=ROOT,
        text=True,
    )
    return ROOT / output.strip() / "hew"


def main():
    parser = argparse.ArgumentParser(description=__doc__.split("\n")[0])
    parser.add_argument("--hew", type=Path, help="the compiler (default: debug build)")
    parser.add_argument("cases", nargs="*", help="case names to run (default: all)")
    args = parser.parse_args()
    hew = (args.hew or default_compiler()).resolve()
    LOGS.mkdir(parents=True, exist_ok=True)

    failures = []

    def fail(name, engine, why):
        failure = f"{name} [{engine}]: {why}"
        failures.append(failure)
        print(f"FAILED {failure}", flush=True)

    sets = {}
    for kind in ("accept", "reject"):
        cases = [header(p) for p in sorted((CASES / kind).glob("*.hew"))]
        if args.cases:
            cases = [c for c in cases if c["name"] in args.cases]
        sets[kind] = []
        for case in cases:
            if problem := malformed(case, kind):
                fail(case["name"], "header", problem)
            else:
                sets[kind].append(case)
    accepted, refused = sets["accept"], sets["reject"]
    for kind, cases in (("accepted", accepted), ("refused", refused)):
        if not cases:
            fail(kind, "corpus", "no cases")

    passed = {engine: 0 for engine in [*NATIVE, "hew check"]}

    def record(name, engine, run):
        try:
            if problem := run():
                raise Failed(problem)
            passed[engine] += 1
            print(f"ok {name} [{engine}]", flush=True)
        except Failed as why:
            fail(name, engine, str(why))

    # Builds run in parallel; the runs are timing sensitive and run one at a time.
    jobs = [(case, engine) for case in accepted for engine in NATIVE]
    with ThreadPoolExecutor(max_workers=os.cpu_count() or 1) as pool:
        binaries = list(pool.map(lambda job: build_native(hew, *job), jobs))
    for (case, engine), binary in zip(jobs, binaries):

        def native():
            if isinstance(binary, Failed):
                raise binary
            return check_run(case, *run_native(case, engine, binary))

        record(case["name"], engine, native)

    for case in refused:
        record(case["name"], "hew check", lambda: check_refused_native(hew, case))

    for engine in NATIVE:
        print(
            f"{engine}: {passed[engine]} of {len(accepted)} accepted cases passed",
            flush=True,
        )
    print(
        f"hew check: {passed['hew check']} of {len(refused)} refused cases refused",
        flush=True,
    )
    if failures:
        raise SystemExit(
            "\n".join(
                [f"{len(failures)} linear cleanup conformance checks failed:"]
                + failures
            )
        )


if __name__ == "__main__":
    main()
