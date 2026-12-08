#!/usr/bin/env python3
"""Run production vector histories on native and WASI, plus emitted Hew code."""

import argparse
import json
from pathlib import Path
import subprocess
import sys

HERE = Path(__file__).resolve().parent
ROOT = HERE.parents[1]
LOGS = HERE / "target/proof-logs/vector-widths"
WASI = """
const fs = require('node:fs');
const {WASI} = require('node:wasi');
(async () => {
  const wasi = new WASI({version:'preview1', args:[], env:{}, preopens:{}, returnOnExit:true});
  const module = await WebAssembly.compile(fs.readFileSync(process.argv[1]));
  const instance = await WebAssembly.instantiate(module, {wasi_snapshot_preview1:wasi.wasiImport});
  process.exitCode = wasi.start(instance);
})().catch(error => { console.error(error); process.exitCode = 1; });
"""


class Failed(Exception):
    pass


def run(name, args):
    result = subprocess.run(
        [str(arg) for arg in args], cwd=ROOT, text=True, capture_output=True
    )
    (LOGS / f"{name}.log").write_text(result.stdout + result.stderr)
    if result.returncode:
        raise Failed(
            f"{name} failed ({result.returncode}); see {LOGS / (name + '.log')}"
        )
    return result.stdout


def wasm(path):
    return ["node", "--no-warnings", "-e", WASI, path]


def check_runtime(bits, target):
    """Production Vec histories on one word width."""
    cargo = ["cargo", "build", "--manifest-path", HERE / "Cargo.toml", "--locked"]
    cargo += ["--features", "vector", "--example", "vector_width"]
    cargo += ["--profile", "histories"]
    run(f"runtime-build-{bits}", cargo + (["--target", target] if target else []))
    metadata = ["cargo", "metadata", "--manifest-path", HERE / "Cargo.toml"]
    metadata += ["--format-version", "1", "--no-deps"]
    metadata = run(f"runtime-metadata-{bits}", metadata)
    target_dir = Path(json.loads(metadata)["target_directory"])
    path = target_dir / (target or "") / "histories/examples/vector_width"
    invocation = wasm(path.with_suffix(".wasm")) if target else [path]
    output = run(f"runtime-{bits}", invocation)
    result = json.loads(output)
    if result["pointer_bits"] != bits or result["violations"]:
        raise Failed(f"Production Vec mismatch on {bits}-bit: {output}")
    print(
        f"Validated production Vec on {bits}-bit"
        f" ({result['histories']} histories, {result['checks']} checks)",
        flush=True,
    )
    return result


def build_compiler():
    run("compiler-build", ["make", "hew-native"])
    wasi_runtime = ["cargo", "build", "--locked", "-p", "hew-runtime"]
    wasi_runtime += ["--no-default-features", "--target", "wasm32-wasip1"]
    run("wasi-runtime-build", wasi_runtime)
    output_dir = ["scripts/cargo-output-dir.py", "--profile", "debug"]
    return ROOT / run("output-dir", [sys.executable, *output_dir]).strip() / "hew"


def check_compiled(compiler, target, level):
    """Vector reads in one compiled Hew program."""
    name = f"hew-{'wasm32' if target else 'native'}-O{level}"
    path = LOGS / (name + (".wasm" if target else ""))
    build = [compiler, "build", HERE / "cases/vector_width.hew"]
    build += ["--emit-llvm", "--opt-level", str(level), "-o", path]
    run(name + "-build", build + (["--target", target] if target else []))
    output = run(name, wasm(path) if target else [path])
    if output != "-1\n-1\n-1\n-1\n22\n22\n":
        raise Failed(f"Generated-code mismatch in {name}: {output!r}")
    print(f"Validated compiled Hew vector reads: {name}", flush=True)
    return {"program": name, "output": output}


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--runtime-only", action="store_true")
    args = parser.parse_args()
    LOGS.mkdir(parents=True, exist_ok=True)
    (LOGS / "report.json").unlink(missing_ok=True)
    report = []
    failures = []

    def attempt(check, *arguments):
        try:
            return check(*arguments)
        except Failed as failure:
            print(f"FAILED {failure}", flush=True)
            failures.append(str(failure))
            return None

    for bits, target in [(64, None), (32, "wasm32-wasip1")]:
        report.append(attempt(check_runtime, bits, target))
    if not args.runtime_only:
        # Without a compiler there is no program to check.
        if compiler := attempt(build_compiler):
            for target in [None, "wasm32-wasip1"]:
                for level in [0, 2]:
                    report.append(attempt(check_compiled, compiler, target, level))
    if failures:
        raise SystemExit("\n".join(["Vector checks failed:"] + failures))
    (LOGS / "report.json").write_text(json.dumps(report, indent=2) + "\n")


if __name__ == "__main__":
    main()
