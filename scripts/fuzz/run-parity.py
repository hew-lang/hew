#!/usr/bin/env python3
"""Differential execution of generated Hew programs on native and sandbox targets.

Each program is compiled and run natively (O0 and O2), as a WASI module under
wasmtime, through the browser compiler and host, and as a sandbox VM package.
Stdout, exit status and the failure category must agree across every engine
and with the generator's model of the program when it has one.
A generated program must compile and run. In the existing suites, report
documented target distinctions and unavailable services apart from executions.

Programs come from `parity_gen` (hew-parity-gen): a deterministic seed range,
or a libFuzzer corpus of `fuzz_parity_gen` inputs rendered through the same
generator. The expensive compile-and-run work stays here, outside libFuzzer.
"""

import argparse
import concurrent.futures
from collections import Counter
import importlib.util
import itertools
import json
import os
import re
import shutil
import subprocess
import sys
import tempfile
import threading
import time
from dataclasses import asdict, dataclass, field
from pathlib import Path
from typing import Optional

_spec = importlib.util.spec_from_file_location(
    "run_oracle", Path(__file__).with_name("run-oracle.py")
)
oracle = importlib.util.module_from_spec(_spec)
sys.modules[_spec.name] = oracle
_spec.loader.exec_module(oracle)
import acceptance_programs  # noqa: E402  (a sibling of this script)

ROOT = Path(__file__).resolve().parents[2]
NODE_HOSTS = {
    "vm": Path(__file__).with_name("parity-vm-host.mjs"),
    "browser": Path(__file__).with_name("parity-browser-host.mjs"),
    "side": Path(__file__).with_name("parity-browser-host.mjs"),
}
SEED = "42"

# ---------------------------------------------------------------------------
# Observations
# ---------------------------------------------------------------------------


@dataclass
class Outcome:
    """What one engine observed for one program."""

    engine: str
    # ok | trap | compile-reject | compile-ice | timeout | crash | output-cap | host-error
    kind: str
    stdout: str = ""
    exit_code: Optional[int] = None
    stderr: str = ""
    detail: str = ""
    sites: list = field(default_factory=list)
    # A cut races the worker threads, so the report can name either state.
    report_races: bool = False

    def key(self) -> tuple:
        return (
            self.kind,
            self.stdout,
            self.exit_code,
            [(kind, code) for kind, code, *_ in _FAILURE_RE.findall(self.stderr)],
            acceptance_programs.reports(self.stderr),
        )


_FAILURE_RE = re.compile(
    r"^hew: (?:secondary )?failure: (\w+) \((-?\d+)\)(?: at (.+?):(\d+):(\d+))?", re.M
)


def failure_kinds(stderr: str) -> tuple:
    """The ordered language failure kinds reported on stderr.

    Positions and program-end reports are compared separately.
    """
    return tuple(match[0] for match in _FAILURE_RE.findall(stderr))


def _clip(text: str, limit: int = 600) -> str:
    return text if len(text) <= limit else text[:limit] + "…"


def _env() -> dict:
    env = dict(os.environ)
    env["HEW_SEED"] = SEED
    env["NO_COLOR"] = "1"
    env.setdefault("HEW_STD", str(ROOT / "std"))
    return env


def _classify_exit(
    engine: str, rc: int, stdout: str, stderr: str, timed_out: bool, capped: bool
) -> Outcome:
    if timed_out:
        return Outcome(engine, "timeout", stdout, None, stderr, "deadline exceeded")
    if capped:
        return Outcome(engine, "output-cap", stdout, None, stderr)
    if rc < 0:
        return Outcome(engine, "crash", stdout, rc, stderr, f"signal {-rc}")
    return Outcome(engine, "ok" if rc == 0 else "trap", stdout, rc, stderr)


class Compiler:
    """A single batch worker caches the standard library across builds."""

    def __init__(self, hew: Path):
        self.proc = subprocess.Popen(
            [str(hew), "tool", "batch", "--jobs", "1"],
            text=True,
            stdin=subprocess.PIPE,
            stdout=subprocess.PIPE,
            env=_env(),
        )

    def close(self):
        self.proc.stdin.close()
        self.proc.wait()

    def build(self, engine, source, entry, output, timeout):
        args = [
            "build",
            "--format=json",
            "-o",
            str(output),
            str(source),
            "--remap-path-prefix",
            f"{source.parents[len(Path(entry).parts) - 1]}=",
            "--remap-path-prefix",
            f"{source.parent}={Path(entry).parent if '/' in entry else ''}",
        ]
        if engine in ("side", "wasi"):
            args += ["--target", "wasm32-wasi"]
        if engine != "wasi":
            args += [
                "--link=dynamic",
                "--opt-level",
                "0" if engine == "native-O0" else "2",
            ]
        self.proc.stdin.write(
            json.dumps({"args": args, "timeout_ms": int(timeout * 1000)}) + "\n"
        )
        self.proc.stdin.flush()
        reply = json.loads(self.proc.stdout.readline())
        if reply["exit"] == 0:
            return None
        detail = reply["stdout"] or reply["stderr"]
        kind = "compile-reject"
        if reply["timed_out"]:
            kind = "timeout"
        elif reply["exit"] != 1 or oracle._contains_any(
            detail, oracle._BUILD_ICE_MARKERS
        ):
            kind = "compile-ice"
        return Outcome(engine, kind, detail=detail)


def run_binary(engine, binary, case, args, env, wasmtime, cap):
    with (
        tempfile.TemporaryDirectory(dir=binary.parent) as directory,
        tempfile.TemporaryFile() as stdin,
    ):
        stdin.write(case.stdin.encode())
        stdin.seek(0)
        for name, fixture in case.fixtures.items():
            dest = Path(directory) / name
            dest.parent.mkdir(parents=True, exist_ok=True)
            shutil.copy(fixture, dest)
        if case.source.name == "wasi_directory_preopen.hew":
            root = Path(directory) / "root"
            for name, target in [
                ("contained", "child/value"),
                ("safe-chain", "contained"),
                ("child/back", "../payload"),
                ("escape", "../outside/value"),
                ("escape-chain", "escape"),
                ("absolute", "/outside/value"),
                ("escape-dir", "../outside"),
                ("host-absolute", str(Path(directory) / "outside/value")),
            ]:
                (root / name).symlink_to(target)
        command = [str(binary), *args]
        if engine == "wasi":
            flags = [
                flag for key, val in env.items() for flag in ("--env", f"{key}={val}")
            ]
            command = [wasmtime, "run", *flags, *command]
        result = oracle._run_binary(
            Path("timeout"),
            case.timeout,
            cap,
            None,
            ("-k", "10", str(case.timeout + 1), *command),
            cwd=directory,
            extra_env=env,
            stdin=stdin,
        )
    return _classify_exit(engine, *result)


class NodeHost:
    """One persistent Node process per worker thread, replaced after a deadline."""

    def __init__(self, engine: str, timeout: float, cap: int):
        self.engine = engine
        self.cap = cap
        self.timeout = timeout
        self.proc: Optional[subprocess.Popen] = None

    def _start(self) -> None:
        env = _env()
        env["HEWPATH"] = str(ROOT)
        self.proc = subprocess.Popen(
            ["timeout", "-k", "10", "86400", "node", str(NODE_HOSTS[self.engine])],
            stdin=subprocess.PIPE,
            stdout=subprocess.PIPE,
            stderr=subprocess.DEVNULL,
            text=True,
            start_new_session=True,
            env=env,
        )
        ready = self._read_line(120)
        if ready is None or not json.loads(ready).get("ready"):
            self.close()
            raise RuntimeError(f"{self.engine} host did not start")

    def _read_line(self, timeout: float) -> Optional[str]:
        result: list = []
        reader = threading.Thread(
            target=lambda: result.append(self.proc.stdout.readline())
        )
        reader.daemon = True
        reader.start()
        reader.join(timeout)
        if reader.is_alive() or not result or not result[0]:
            return None
        return result[0]

    def close(self) -> None:
        if self.proc is not None:
            try:
                os.killpg(self.proc.pid, 9)
            except ProcessLookupError:
                # Process group is already gone; close() is best-effort and idempotent.
                pass
            self.proc.wait()
            self.proc = None

    def run(self, program: dict, timeout: Optional[float] = None) -> Outcome:
        if self.proc is None:
            self._start()
        timeout = timeout or self.timeout
        request = {**program, "cap": self.cap, "timeout": int(timeout * 1000)}
        self.proc.stdin.write(json.dumps(request) + "\n")
        self.proc.stdin.flush()
        line = self._read_line(timeout + 120 if "project" in program else timeout + 5)
        if line is None:
            self.close()
            return Outcome(self.engine, "timeout", detail="deadline exceeded")
        reply = json.loads(line)
        if reply["phase"] == "host":
            return Outcome(self.engine, "host-error", detail=_clip(reply["error"]))
        if reply["phase"] == "compile":
            if "error" in reply:
                return Outcome(self.engine, "compile-ice", detail=_clip(reply["error"]))
            return Outcome(
                self.engine,
                "compile-reject",
                detail=json.dumps(reply["diagnostics"]),
            )
        status = reply["status"]
        stdout, stderr = reply["stdout"], reply["stderr"]
        # The parity runner's contract: a run without an exit code fails with 1.
        code = 1 if reply["exit_code"] is None else reply["exit_code"]
        detail = _clip(
            json.dumps({"status": status, "failures": reply.get("failures")})
        )
        if status in ("sandbox_rejected", "compile_error") or reply.get("rejections"):
            return Outcome(
                self.engine,
                "compile-reject",
                stdout,
                code,
                stderr,
                _clip(json.dumps(reply.get("rejections"))),
            )
        if status == "budget_exhausted":
            return Outcome(
                self.engine, "timeout", stdout, None, stderr, "step budget exhausted"
            )
        if status in ("runtime_failure",) and not failure_kinds(stderr):
            return Outcome(self.engine, "host-error", stdout, code, stderr, detail)
        return Outcome(
            self.engine,
            "ok" if code == 0 else "trap",
            stdout,
            code,
            stderr,
            detail if code else "",
            reply.get("sites", []),
        )


# ---------------------------------------------------------------------------
# Comparison
# ---------------------------------------------------------------------------


@dataclass
class Result:
    name: str
    outcomes: list = field(default_factory=list)
    expected: Optional[dict] = None
    mismatch: Optional[str] = None
    disposition: Optional[str] = None


def diagnostic_key(diagnostic):
    """Compare the two diagnostic formats at UTF-8 byte offsets."""

    def location(entry):
        span = entry.get("span") or {}
        return (
            entry.get("file", entry.get("source_module")),
            span.get("start_byte", span.get("start")),
            span.get("end_byte", span.get("end")),
        )

    return (
        diagnostic.get("code", diagnostic.get("kind")),
        diagnostic["severity"],
        diagnostic["channel"],
        location(diagnostic),
        diagnostic["message"],
        diagnostic.get("help", diagnostic.get("suggestions")),
        [(location(note), note["message"]) for note in diagnostic["notes"]],
        [
            (
                fix["title"],
                fix["applicability"],
                [(location(edit), edit["new_text"]) for edit in fix["edits"]],
            )
            for fix in diagnostic["fixes"]
        ],
    )


def disposition(case, result):
    """Recognize a target contract only after checking its actual evidence."""
    pair = {o.engine: o for o in result.outcomes}
    side, web = pair.get("side"), pair.get("browser")
    if not side or not web:
        return None
    name = case.source.stem
    if side.kind == web.kind == "compile-reject":
        try:
            cli, browser = (
                [diagnostic_key(d) for d in json.loads(o.detail)] for o in (side, web)
            )
        except (ValueError, KeyError, TypeError):
            return None
        if (
            case.id == "example-native-c"
            and "declares [native]" in side.detail
            and "native_c_lightness" in web.detail
        ):
            return "platform: native C package"
        if (
            case.id == "sched-send-then-block"
            and "env.usleep" in side.detail
            and "does not export usleep" in web.detail
        ):
            return "platform: POSIX usleep"
        if cli != browser:
            return None
        errors = [d for d in cli if d[1] == "error"]
        if not errors:
            return None
        if "wasi" not in case.engines and all(
            d[0] == "E_TARGET_UNSUPPORTED" and d[4] in REFUSALS for d in errors
        ):
            return "capability refusal"
        if (
            name in ("int_negate_min_literal_no_trap", "pointer_width_native64")
            and errors[0][0] == "E_LITERAL_OUT_OF_RANGE"
            and "isize" in errors[0][4]
        ):
            return "spec: pointer width"
        if case.id.startswith(
            ("examples/machine/reject_", "examples/v05/linear/reject/")
        ) and all(d[0] in ("E_MACHINE_DECLARATION", "E_MUST_CONSUME") for d in errors):
            return "harness: negative source"
        return None
    if (
        side.kind == "host-error"
        and web.kind == "compile-reject"
        and name in ("asan_fixture_leak_probe", "composite_resource_close_once_asan")
    ):
        if (
            re.search(r'"(malloc|free)": imported function does not match', side.detail)
            and "unsupported ABI for malloc" in web.detail
        ):
            return "platform: native allocator ABI"
        return None
    if (
        side.kind not in ("ok", "trap")
        or side.key() != web.key()
        or side.stderr != web.stderr
    ):
        return None
    # These distinctions are visible even when both web producers agree.
    native = [o for o in result.outcomes if o.engine.startswith("native")]
    if name == "metrics_smoke" and native:
        # Heap usage can vary even between the two native builds. The
        # application measurements must still agree in full.
        def application(output):
            return output[output.find("# TYPE app_requests ") :]

        if all(
            o.kind == "ok"
            and not o.stderr
            and o.stdout.endswith("metrics_smoke: OK\n")
            and application(o.stdout) == application(side.stdout)
            for o in result.outcomes
        ):
            return "platform: runtime counters"
        return None
    if not native or any(
        o.kind not in ("ok", "trap")
        or o.key() != native[0].key()
        or (
            case.stdout is not None
            and (o.stdout, o.exit_code) != (case.stdout, case.exit)
        )
        or (
            case.reports is not None
            and acceptance_programs.reports(o.stderr) != case.reports
        )
        for o in native
    ):
        return None
    if (
        case.id.startswith("offload-")
        and side.exit_code == case.exit
        and not side.stderr
    ):
        if (
            case.id == "offload-exit-leaves-abandoned-call"
            and side.stdout == "completed\n"
        ) or (
            case.id == "offload-abandoned-calls-starve-nothing"
            and side.stdout == "gave up 0\nslept\nfrom actor\nmain after actor\n"
        ):
            return "spec: synchronous offload"
    if case.id.endswith("-safepoints-threads") and (side.stdout, side.exit_code) == (
        case.stdout,
        case.exit,
    ):
        if acceptance_programs.reports(side.stderr) == case.reports.replace(
            " handler turn: running on worker N", ": runnable"
        ):
            return "spec: runnable on the driver"
    if (
        case.id == "crash-info-shed-trace"
        and side.exit_code == 1
        and ": missing trace\n" in side.stderr
    ):
        return "platform: native backtrace"
    if (
        name == "wasi_errno_helpers"
        and side.exit_code == native[0].exit_code == 0
        and side.stdout.startswith("NotFound(44):")
    ):
        return "platform: OS error numbers"
    if (
        side.exit_code == 1
        and native[0].exit_code == 0
        and failure_kinds(side.stderr) == ("UserPanic",)
    ):
        if (
            name == "wasi_directory_preopen"
            and "follow a local link: NotFound(44)" in side.stderr
        ):
            return "platform: symbolic links"
        if (
            case.tests
            and name in ("fs_stream_test", "io_error_cancelled_test")
            and re.search(
                r"OS error\(2[01]\)|errno (111|125|89|995)\b|AlreadyExists\(183\)",
                side.stderr,
            )
        ):
            return "platform: OS error numbers"
    return None


REFUSALS = {
    f"{label} are not supported on WASM32 — {reason}"
    for line in (ROOT / "docs/wasm-capability-matrix.md").read_text().splitlines()
    if "| Reject (" in line
    for label, _, reason in [line.split(" | ")[2:5]]
}


def compare(result: Result) -> None:
    """Record the first disagreement, if any, as a one-line reason."""
    reference = result.outcomes[0]
    for outcome in result.outcomes:
        if outcome.kind not in ("ok", "trap"):
            result.mismatch = f"{outcome.engine}: {outcome.kind}"
            return
    for outcome in result.outcomes[1:]:
        fixed = -1 if outcome.report_races or reference.report_races else None
        if outcome.key()[:fixed] != reference.key()[:fixed]:
            result.mismatch = f"{outcome.engine} differs from {reference.engine}"
            return
    located = [o for o in result.outcomes if o.engine != "vm"]
    if located:
        entries = acceptance_programs.OVERFLOW_REPORTS.get(result.name)
        if entries:
            for outcome in located:
                if outcome.stderr not in entries:
                    result.mismatch = (
                        f"{outcome.engine} did not report a recursive entry"
                    )
                    return
        sites = [m[2:] for m in _FAILURE_RE.findall(located[0].stderr)]
        for outcome in located[1:]:
            if (
                not entries
                and [m[2:] for m in _FAILURE_RE.findall(outcome.stderr)] != sites
            ):
                result.mismatch = f"{outcome.engine} differs from {located[0].engine} on failure position"
                return
        # A single VM document has a fixed name. The callback supplies
        # actor and cleanup sites in the order they reached stderr.
        for outcome in result.outcomes:
            if outcome.engine == "vm":
                positions = [
                    (str(p["line"]), str(p["column"])) if p else ("", "")
                    for p in outcome.sites
                ]
                if positions != [s[1:] for s in sites]:
                    result.mismatch = "VM failure positions differ"
                    return
    expected = result.expected
    if expected is not None:
        kinds = failure_kinds(reference.stderr)
        if reference.stdout != expected["stdout"]:
            result.mismatch = "all engines differ from the generator's model (stdout)"
        elif reference.exit_code != int(expected["trap"] is not None):
            result.mismatch = "all engines differ from the generator's model (exit)"
        elif expected["trap"] is not None and (
            not kinds or kinds[-1] != expected["trap"]
        ):
            result.mismatch = (
                "all engines differ from the generator's model (failure kind)"
            )


def render_programs(
    generator: Path, out: Path, seeds: Optional[str], corpus: Optional[Path]
) -> list[Path]:
    args = [str(generator), "--out", str(out)]
    if seeds:
        args += ["--seeds", seeds]
    if corpus:
        args += ["--corpus", str(corpus)]
    subprocess.run(args, check=True)
    return sorted(out.glob("*.hew"))


def evaluate(case, compiler, wasmtime, engines, hosts, work, timeout, cap):
    """Compile a test module once and run each entry in its own guest."""
    generated = isinstance(case, Path)
    if generated:
        model = case.with_suffix(".json")
        expected = json.loads(model.read_text()) if model.exists() else None
        case = acceptance_programs.Case(case.name, case, None, None, timeout=timeout)
    else:
        expected = None
    runs = case.tests or {"": case.exit}
    results = {
        test: Result(case.id + ("::" + test if test else ""), expected=expected)
        for test in runs
    }
    entry, files = acceptance_programs.project(case.source)
    audit = "audit" in engines
    if audit:
        engines = ["side", "browser", "native-O0", "native-O2"]
    for engine in engines:
        if audit and engine.startswith("native"):
            # CI already runs both optimization levels against the manifest.
            # Replay whenever either WASI execution or stderr needs evidence.
            observed = next(iter(results.values())).outcomes
            if not case.reports and all(
                not o.stderr and (o.stdout, o.exit_code) == (case.stdout, case.exit)
                for o in observed
                if o.engine in ("side", "browser")
            ):
                break
        if engine.startswith("native") and not generated:
            # Never launch a native service to confirm a browser refusal.
            if any(
                o.kind not in ("ok", "trap")
                for o in next(iter(results.values())).outcomes
                if o.engine in ("side", "browser")
            ):
                continue
        artifact = work / ("main.wasm" if engine in ("side", "wasi") else "main")
        failure = None
        if engine in ("side", "wasi", "native-O0", "native-O2"):
            failure = compiler.build(
                engine, case.source, entry, artifact, max(timeout, 120)
            )
        for index, (test, result) in enumerate(results.items()):
            if failure:
                result.outcomes.append(failure)
                continue
            env = {"HEW_SEED": SEED, "HEW_DETERMINISTIC": case.schedule, **case.env}
            threads = (
                engine.startswith("native")
                and case.stdout is not None
                and ("threads" in case.engines or case.id.startswith("offload-"))
                and "driver" not in case.engines
            )
            if case.schedule is None or threads:
                env.pop("HEW_DETERMINISTIC", None)
            args = [test] if test else case.argv
            if engine in ("side", "browser"):
                program = (
                    {"module": str(artifact)}
                    if engine == "side"
                    else {"entry": entry, "project": files}
                )
                outcome = hosts[engine].run(
                    {
                        **({"repeat": True} if index else program),
                        "args": [case.id, *args],
                        "env": env,
                        "files": case.fixtures,
                        "stdin": case.stdin,
                    },
                    case.timeout,
                )
                if outcome.kind in ("compile-reject", "compile-ice"):
                    failure = outcome
            elif engine == "vm":
                outcome = hosts[engine].run({"source": files[entry]})
            else:
                outcome = run_binary(engine, artifact, case, args, env, wasmtime, cap)
            # The manifest states a report wherever the schedule fixes it.
            outcome.report_races = threads and case.reports is None
            result.outcomes.append(outcome)
        artifact.unlink(missing_ok=True)
    for test, result in results.items():
        compare(result)
        pair = {o.engine: o for o in result.outcomes}
        if not result.mismatch and "side" in pair and "browser" in pair:
            if (
                result.name not in acceptance_programs.OVERFLOW_REPORTS
                and pair["side"].stderr != pair["browser"].stderr
            ):
                result.mismatch = "browser differs from side on stderr"
        for outcome in result.outcomes:
            if result.mismatch:
                break
            if test and runs[test] and not failure_kinds(outcome.stderr):
                result.mismatch = f"{outcome.engine} expected a Hew fault"
                break
            if (
                (case.stdout is not None and outcome.stdout != case.stdout)
                or (runs[test] is not None and outcome.exit_code != runs[test])
                or (
                    case.reports is not None
                    and acceptance_programs.reports(outcome.stderr) != case.reports
                )
            ):
                result.mismatch = f"{outcome.engine} differs from the expectation"
        if not generated and result.mismatch:
            result.disposition = disposition(case, result)
            if result.disposition:
                result.mismatch = None
    return list(results.values())


def describe(result: Result) -> str:
    lines = [f"MISMATCH {result.name}: {result.mismatch}"]
    for outcome in result.outcomes:
        lines.append(
            f"  {outcome.engine}: {outcome.kind} exit={outcome.exit_code} "
            f"stdout={_clip(outcome.stdout, 300)!r} stderr={_clip(outcome.stderr, 300)!r}"
            + (f" detail={_clip(outcome.detail)!r}" if outcome.detail else "")
        )
    if result.expected is not None:
        lines.append(
            f"  model: stdout={_clip(result.expected['stdout'], 300)!r} trap={result.expected['trap']!r}"
        )
    return "\n".join(lines)


def main() -> int:
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--hew", type=Path, required=True)
    parser.add_argument(
        "--generator", type=Path, required=True, help="the parity_gen binary"
    )
    parser.add_argument(
        "--seeds", help="seed range START..END rendered by the generator"
    )
    parser.add_argument(
        "--corpus", type=Path, help="libFuzzer corpus of fuzz_parity_gen inputs"
    )
    parser.add_argument(
        "--programs", type=Path, help="an existing directory of rendered programs"
    )
    parser.add_argument(
        "--acceptance",
        metavar="REGEX",
        help="core-acceptance cases by id; engines side and browser",
    )
    parser.add_argument(
        "--additional",
        metavar="REGEX",
        help="tests/hew, vertical slices and examples by path",
    )
    parser.add_argument(
        "--proof",
        choices=("quick", "full"),
        help="replay the browser parity comparison",
    )
    parser.add_argument("--partition", default="0/1", help="zero-based shard K/N")
    parser.add_argument(
        "--chromium",
        type=Path,
        help="write matched acceptance cases with LLVM stderr for a browser replay",
    )
    parser.add_argument("--json", type=Path, help="write every result here")
    parser.add_argument("--engines")
    parser.add_argument(
        "--jobs", type=int, default=min(6, max(1, (os.cpu_count() or 2) // 2))
    )
    parser.add_argument("--timeout", type=float, default=30)
    parser.add_argument("--output-cap", type=int, default=1024 * 1024)
    parser.add_argument("--keep", type=Path, help="copy mismatching programs here")
    args = parser.parse_args()

    suite = args.acceptance is not None or args.additional is not None
    default = (
        "side,browser,native-O0,native-O2"
        if suite
        else "native-O0,native-O2,wasi,vm,browser"
    )
    engines = (args.engines or default).split(",")
    shard, partitions = map(int, args.partition.split("/"))
    if not 0 <= shard < partitions:
        parser.error("expected a partition K/N with 0 <= K < N")
    if suite and set(engines) & {"vm", "wasi"}:
        parser.error(
            "acceptance and additional suites use side, browser and native engines"
        )
    if args.chromium and not (
        args.proof == "full" or (args.acceptance is not None and "side" in engines)
    ):
        parser.error("--chromium requires a full comparison or acceptance with side")
    if args.proof == "quick":
        engines = ["native-O2", "side", "browser"]
    if args.proof == "full":
        engines = ["native-O0", "native-O2", "side", "browser", "wasi", "vm"]
    if not engines or set(engines) - {"native-O0", "native-O2", "wasi", *NODE_HOSTS}:
        parser.error(
            f"expected native-O0, native-O2, wasi, side, vm or browser, got {args.engines!r}"
        )
    wasmtime = None
    if "wasi" in engines:
        wasmtime = shutil.which("wasmtime") or str(
            Path.home() / ".wasmtime/bin/wasmtime"
        )
        if not Path(wasmtime).exists() and not shutil.which(wasmtime):
            parser.error("the wasi engine needs wasmtime on PATH or in ~/.wasmtime/bin")

    with tempfile.TemporaryDirectory(prefix="hew-parity-") as directory:
        work = Path(directory)
        if args.proof:
            directory = work / "programs"
            seed_range = "930000..935000" if args.proof == "full" else "930000..930032"
            corpus = ROOT / "hew-parser/fuzz/corpus/fuzz_parity_gen"
            render_programs(
                args.generator,
                directory,
                seed_range,
                corpus if args.proof == "full" and corpus.is_dir() else None,
            )
            subprocess.run(
                [args.generator, "--out", directory, "--boundaries"], check=True
            )
            programs = sorted(directory.glob("*.hew"))
            if any(not source.with_suffix(".json").is_file() for source in programs):
                parser.error("generated probe without an expectation")
            print(
                f"{len(programs)} generated and fixed probes, {len({p.read_bytes() for p in programs})} distinct sources",
                flush=True,
            )
            if args.proof == "full":
                programs += acceptance_programs.load()
                programs += acceptance_programs.additional(work, "", args.hew.resolve())
        elif args.acceptance is not None:
            programs = acceptance_programs.load(args.acceptance)
        elif args.additional is not None:
            programs = acceptance_programs.additional(
                work, args.additional, args.hew.resolve()
            )
        elif args.programs:
            programs = sorted(args.programs.glob("*.hew"))
        else:
            if not args.seeds and not args.corpus:
                parser.error("one of --seeds, --corpus or --programs is required")
            programs = render_programs(
                args.generator, work / "programs", args.seeds, args.corpus
            )
        programs = programs[shard::partitions]
        if not programs:
            parser.error("no programs to run")

        local = threading.local()
        hosts: list = []
        hosts_lock = threading.Lock()

        def task(src) -> list[Result]:
            if not hasattr(local, "host"):
                local.compiler = Compiler(args.hew.resolve())
                local.host = {
                    engine: NodeHost(engine, args.timeout, args.output_cap)
                    for engine in engines
                    if engine in NODE_HOSTS
                }
                local.work = Path(tempfile.mkdtemp(dir=work))
                with hosts_lock:
                    hosts.extend([local.compiler, *local.host.values()])
            selected = engines
            if args.proof == "full":
                if isinstance(src, acceptance_programs.Case):
                    selected = (
                        ["side", "browser", "audit"]
                        if src.stdout is not None
                        else ["side", "browser", "native-O0", "native-O2"]
                    )
                elif src.name.startswith("seed-") and int(src.stem[5:]) >= 930500:
                    selected = ["native-O2", "side", "browser"]
            return evaluate(
                src,
                local.compiler,
                wasmtime,
                selected,
                local.host,
                local.work,
                args.timeout,
                args.output_cap,
            )

        started = time.monotonic()
        mismatches = 0
        classified = Counter()
        results = []
        try:
            with concurrent.futures.ThreadPoolExecutor(args.jobs) as pool:
                for result in itertools.chain.from_iterable(pool.map(task, programs)):
                    results.append(result)
                    if args.proof and len(results) % 500 == 0:
                        print(
                            f"Compared {len(results)} programs in {time.monotonic() - started:.1f}s",
                            flush=True,
                        )
                    if result.disposition:
                        classified[result.disposition] += 1
                    if result.mismatch:
                        mismatches += 1
                        print(describe(result), flush=True)
                        if (
                            args.keep
                            and not args.proof
                            and args.acceptance is None
                            and args.additional is None
                        ):
                            args.keep.mkdir(parents=True, exist_ok=True)
                            source = next(p for p in programs if p.name == result.name)
                            shutil.copy(source, args.keep / source.name)
                            model = source.with_suffix(".json")
                            if model.exists():
                                shutil.copy(model, args.keep / model.name)
        finally:
            for host in hosts:
                host.close()
        elapsed = time.monotonic() - started
    if args.chromium:
        by_name = {r.name: r for r in results}
        replay = []
        for case in programs:
            if isinstance(case, acceptance_programs.Case) and case.stdout is not None:
                result = by_name[case.id]
                if not result.mismatch and not result.disposition:
                    stderr = next(
                        o.stderr for o in result.outcomes if o.engine == "side"
                    )
                    replay.append(acceptance_programs.chromium(case, stderr))
        args.chromium.write_text(json.dumps(replay))
        print(f"Chromium replay covers {len(replay)} matching cases")
    if args.json:
        args.json.write_text(json.dumps([asdict(result) for result in results]))
    total = len(results)
    for reason, count in sorted(classified.items()):
        print(f"  {count:5}  {reason}")
    for group, count in Counter(
        ",".join(o.engine for o in r.outcomes) for r in results
    ).items():
        print(f"  {count:5}  {group}")
    if args.proof:
        groups = {}
        for result in results:
            group = (
                result.name.split("/")[0]
                if "/" in result.name
                else ("probes" if result.name.endswith(".hew") else "acceptance")
            )
            counts = groups.setdefault(group, Counter())
            counts["total"] += 1
            if not result.disposition and not result.mismatch:
                counts["matches"] += 1
        for group, counts in groups.items():
            print(f"{group}: {counts['matches']}/{counts['total']} matching executions")
    distinct = sum(classified.values())
    print(
        f"Parity: {total} programs, {total - mismatches - distinct} agree, {distinct} classified, {mismatches} mismatches, "
        f"{elapsed:.1f}s ({total / elapsed if elapsed else 0:.2f} programs/s)"
    )
    return int(mismatches != 0)


if __name__ == "__main__":
    sys.exit(main())
