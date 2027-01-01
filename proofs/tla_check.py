#!/usr/bin/env python3
"""Run a TLA+ protocol's checks with TLC.

A manifest names the module, its models (TLC constants) and its checks. Each
check names one property of one model: an invariant, an action (a rule about
every step) or a temporal property. A rule must hold on its model; a mutation
witness must be rejected with a counterexample for the property it names. A
rule that fails is reported with the finding the manifest names for it, and
the run fails.
"""

import argparse
from concurrent.futures import ThreadPoolExecutor
import json
import os
from pathlib import Path
import re
import subprocess
import sys
import shutil

DEFAULT_JAR = Path.home() / ".local/share/tlaplus/tla2tools.jar"


def value(v):
    if isinstance(v, bool):
        return "TRUE" if v else "FALSE"
    if isinstance(v, int):
        return str(v)
    return json.dumps(v)


def config(model, mutation, checks):
    constants = dict(model["constants"])
    if mutation:
        constants["Mutation"] = mutation
    lines = [f"SPECIFICATION {model['spec']}", "CONSTANTS"]
    lines += [f"  {k} = {value(v)}" for k, v in constants.items()]
    lines += [
        f"{'INVARIANT' if c['kind'] == 'invariant' else 'PROPERTY'} {c['property']}"
        for c in checks
    ]
    lines += ["CHECK_DEADLOCK FALSE", ""]
    return "\n".join(lines)


def outcome(text):
    """Return (verdict, violated invariant or None, states) from TLC output."""
    states = re.findall(r"([\d,]+) distinct states found", text)
    count = int(states[-1].replace(",", "")) if states else 0
    invariant = re.search(r"Error: Invariant (\S+) is violated", text)
    if invariant:
        return "violated", invariant.group(1), count
    action = re.search(r"Error: Action property (\S+) is violated", text)
    if action:
        return "violated", action.group(1), count
    if "Error: Temporal properties were violated" in text:
        return "violated", None, count
    if "Model checking completed. No error has been found." in text:
        return "holds", None, count
    return "error", None, count


def record_fields(value):
    """Split a TLA+ record's top-level fields: `[a |-> 1, b |-> [c |-> 2]]`."""
    inner, depth, field, fields, i = value.strip()[1:-1], 0, "", [], 0
    while i < len(inner):
        pair = inner[i : i + 2]
        if pair in ("<<", ">>"):
            depth += 1 if pair == "<<" else -1
            field += pair
            i += 2
            continue
        ch = inner[i]
        depth += (ch in "[{(") - (ch in "]})")
        if ch == "," and depth == 0:
            fields.append(field)
            field = ""
        else:
            field += ch
        i += 1
    fields.append(field)
    pairs = [f.split(" |-> ", 1) for f in fields]
    if not all(len(p) == 2 for p in pairs):
        return None
    return {k.strip(): " ".join(v.split()) for k, v in pairs}


def summarize(text):
    """Render a TLC counterexample as each step's action and the state fields it changed.

    A spec with one record variable has that record's fields reported instead.
    """
    parts = re.split(r"\nState (\d+): ", text)
    previous, lines = {}, []
    for number, body in zip(parts[1::2], parts[2::2]):
        head, _, rest = body.partition("\n")
        state = rest.split("\n\n")[0]
        fields = {}
        for match in re.finditer(
            r"(?:^|\n)(?:/\\ )?(\w+) = ((?:.|\n)*?)(?=\n/\\ \w+ = |\Z)", state
        ):
            fields[match.group(1)] = " ".join(match.group(2).split())
        if len(fields) == 1:
            (only,) = fields.values()
            if only.startswith("[") and " |-> " in only:
                fields = record_fields(only) or fields
        action = head.strip().split(" line ")[0].lstrip("<").rstrip(">")
        lines.append(f"{number}: {action}")
        lines += [f"    {k} = {v}" for k, v in fields.items() if previous.get(k) != v]
        previous = fields
    return "\n".join(lines) + "\n"


def tlc(jar, module_dir, module, cfg_text, name, scratch, workers):
    cfg = scratch / f"{name}.cfg"
    cfg.write_text(cfg_text)
    # TLC unpacks its standard modules here and deletes them when it exits, so
    # runs that share a directory can lose a module while they parse it.
    unpacked = scratch / f"{name}.tmp"
    unpacked.mkdir()
    command = [
        "java",
        "-XX:+UseParallelGC",
        # Bounded so that several runs fit in memory at once; the largest
        # model here needs well under this.
        "-Xmx4g",
        f"-Djava.io.tmpdir={unpacked}",
        "-cp",
        str(jar),
        "tlc2.TLC",
        "-workers",
        str(workers),
        "-metadir",
        str(scratch / f"{name}.meta"),
        "-config",
        str(cfg),
        f"{module}.tla",
    ]
    result = subprocess.run(command, capture_output=True, text=True, cwd=module_dir)
    text = result.stdout + result.stderr
    (scratch / f"{name}.out").write_text(text)
    return text


def run_group(jar, module_dir, manifest, key, checks, scratch, workers):
    """Check one model's invariants and actions, or one temporal property.

    An action holds of every step, so TLC checks it with the invariants while
    it finds the states. TLC stops at the first one violated, so that one is
    recorded with its trace and the rest are checked again without it; the
    ones left hold when a run completes. A temporal property is a group of
    its own: TLC does not name the one a liveness trace violates, and checking
    several in one run costs more than checking each alone.
    """
    model_name, mutation = key[:2]
    model = manifest["models"][model_name]
    module = model.get("module", manifest.get("module"))
    pending = {c["property"]: c for c in checks}
    results = {}
    while pending:
        batch = list(pending)
        name = "-".join(
            [model_name, mutation or "none"]
            + ([batch[0]] if checks[0]["kind"] == "property" else [])
            + [str(len(results))]
        )
        text = tlc(
            jar,
            module_dir,
            module,
            config(model, mutation, pending.values()),
            name,
            scratch,
            workers,
        )
        verdict, invariant, states = outcome(text)
        if verdict == "violated":
            failed = invariant or batch[0]
            trace = scratch / f"{model_name}-{failed}-{mutation or 'none'}.trace"
            trace.write_text(summarize(text))
            results[failed] = ("violated", states, trace)
            del pending[failed]
            continue
        for prop in batch:
            results[prop] = (verdict, states, scratch / f"{name}.out")
            del pending[prop]
    return results


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("manifest", type=Path)
    parser.add_argument("--only", help="run only checks whose name contains this text")
    parser.add_argument(
        "--workers",
        type=int,
        default=int(os.environ.get("TLC_WORKERS", "4")),
        help="TLC worker threads for each run (default 4)",
    )
    parser.add_argument(
        "--jobs",
        type=int,
        default=int(os.environ.get("TLC_JOBS", "0")),
        help="TLC runs at once (default: cores divided by --workers, at least 3)",
    )
    parser.add_argument(
        "--out",
        type=Path,
        help="TLC output and traces (default proofs/target/tla/<protocol>)",
    )
    args = parser.parse_args()

    jar = Path(os.environ.get("TLA2TOOLS") or DEFAULT_JAR).expanduser()
    if not jar.is_file():
        raise SystemExit(f"tla2tools.jar not found at {jar}; set TLA2TOOLS")
    manifest = json.loads(args.manifest.read_text())
    module_dir = args.manifest.resolve().parent
    out = args.out or Path(__file__).resolve().parent / "target/tla" / module_dir.name
    if out.exists():
        shutil.rmtree(out)
    out.mkdir(parents=True)

    groups = {}
    for check in manifest["checks"]:
        label = (
            f"{check['model']}-{check['property']}-{check.get('mutation') or 'none'}"
        )
        if args.only and args.only not in label:
            continue
        key = (check["model"], check.get("mutation"))
        if check["kind"] == "property":
            key += (check["property"],)
        groups.setdefault(key, []).append(check)

    # Most models are too small to keep every worker busy, so a small machine
    # finishes sooner with a few runs sharing its cores.
    jobs = args.jobs or max(3, (os.cpu_count() or 1) // args.workers)
    failures = []
    with ThreadPoolExecutor(max_workers=jobs) as pool:
        running = [
            pool.submit(
                run_group, jar, module_dir, manifest, key, checks, out, args.workers
            )
            for key, checks in groups.items()
        ]
        for future, checks in zip(running, groups.values()):
            results = future.result()
            for check in checks:
                name = f"{check['model']}-{check['property']}-{check.get('mutation') or 'none'}"
                verdict, states, trace = results[check["property"]]
                expected = check.get("expect") or (
                    "violated" if check.get("mutation") else "holds"
                )
                if verdict == expected:
                    print(f"ok    {name}: {verdict} ({states} states)", flush=True)
                    continue
                if verdict == "error":
                    reason = f"TLC did not finish; see {trace}"
                elif expected == "violated":
                    reason = "the mutation was not rejected"
                else:
                    reason = check.get("finding") or "no finding recorded for this rule"
                print(f"FAIL  {name}: {verdict} ({states} states)", flush=True)
                print(f"      {reason}", flush=True)
                print(f"      trace: {trace}", flush=True)
                failures.append(name)
    if failures:
        print(f"{len(failures)} check(s) failed")
        sys.exit(1)


if __name__ == "__main__":
    main()
