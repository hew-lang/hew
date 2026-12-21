"""S14. Run with make test-blocking-on on an idle Linux host."""

import os
from pathlib import Path
import subprocess
import sys
import tempfile

HERE = Path(__file__).resolve().parent
ROOT = HERE.parents[2]
HEW = Path(sys.argv[1]).resolve()
SAFETY = Path(sys.argv[2]).resolve()
ENV = dict(
    os.environ,
    HEW_WORKERS="1",
    HEW_BLOCKING_ON_THREADS="1",
    ASAN_OPTIONS="detect_leaks=1:halt_on_error=1",
)


def run(*command, sanitize=False, delay=None):
    env = ENV.copy()
    if delay is not None:
        env["BO_HOOK_MS"] = str(delay)
    if sanitize:
        env.update(HEW_SANITIZE_ADDRESS="1", LSAN_OPTIONS="")
    return subprocess.run(
        command,
        cwd=ROOT,
        env=env,
        check=True,
        timeout=300,
        stdout=subprocess.PIPE,
        text=True,
    ).stdout.strip()


def gate(work):
    # A plain extern cannot borrow a resource. Keep the same opaque pointer,
    # explicit close and C implementation in the control, omitting auto-close.
    latency = (HERE / "latency.hew").read_text()
    plain = latency.replace("#[resource]\n", "").replace(
        "    #[blocking_on(conn)]\n", ""
    )
    plain = plain.replace('.expect("C call")', "")
    (work / "plain.hew").write_text(plain)
    for case in ("latency", "plain", "pool", "cancel", "cancel-asan"):
        sanitize = ["-fsanitize=address"] if case == "cancel-asan" else []
        obj = work / "probe.o"
        for opt in ("0", "2"):
            run(
                "clang",
                "-std=c11",
                "-g",
                f"-O{opt}",
                *sanitize,
                "-c",
                HERE / "probe.c",
                "-o",
                obj,
            )
            source = case.removesuffix("-asan")
            src = (work if case == "plain" else HERE) / f"{source}.hew"
            exe = work / case
            run(
                SAFETY if sanitize else HEW,
                "build",
                src,
                "--opt-level",
                opt,
                "--link-lib",
                obj,
                "--emit-llvm",
                "-o",
                exe,
                sanitize=bool(sanitize),
            )
            if sanitize:
                ir = exe.with_suffix(".ll").read_text()
                if "sanitize_address" not in ir or "@__asan_init" not in ir:
                    raise AssertionError("missing ASan instrumentation in Hew")
            if source == "cancel":
                for delay in (25, 300):
                    result = run(exe, sanitize=bool(sanitize), delay=delay)
                    loser, stop, scope, deadline, closed = result.splitlines()
                    if (stop, scope, closed) != ("stop", "deadline", "closed"):
                        raise AssertionError(result)
                    timings = (("select", int(loser)), ("deadline", int(deadline)))
                    for path, late in timings:
                        print(
                            f"{case} O{opt} {delay} ms hook, {path}: max lateness {late / 1e6:.3f} ms",
                            flush=True,
                        )
                        if late >= 20_000_000:
                            raise AssertionError("S14 interrupt isolation failed")
                continue
            result = run(exe)
            if case in ("latency", "plain"):
                elapsed, late = map(int, result.split())
                print(
                    f"{case} O{opt}: C {elapsed / 1e6:.3f} ms, max lateness {late / 1e6:.3f} ms",
                    flush=True,
                )
                if elapsed < 500_000_000 or (late < 20_000_000) != (case == "latency"):
                    raise AssertionError("S14 latency or negative control failed")
            else:
                if result != "isolated":
                    raise AssertionError(result)
                print(f"{case} O{opt}: {result}", flush=True)


if __name__ == "__main__":
    with tempfile.TemporaryDirectory(prefix="blocking-on-") as directory:
        gate(Path(directory))
