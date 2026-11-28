#!/usr/bin/env python3
"""Compile every proof host configuration against the current runtime source.

The hosts include production runtime files by path, so a moved, renamed or
newly imported item breaks them. Each feature is checked alone, as the proof
runners build it, and every failure is reported before the check fails.
"""

from pathlib import Path
import subprocess
import sys
import tempfile
import tomllib

HERE = Path(__file__).resolve().parent / "runtime_protocols"
READY_GATE = HERE.parent / "ready_gate/Cargo.toml"
# Single-file Kani hosts; their harnesses are `cfg(kani)`, the rest compiles.
STANDALONE = [
    HERE.parent / "ready_gate/check.rs",
    HERE.parent / "request_deadline/check.rs",
]
sys.path.insert(0, str(HERE))
from run import LIBRARY_TESTS  # noqa: E402


def check(manifest, *args):
    command = [
        "cargo",
        "check",
        "--manifest-path",
        str(manifest),
        "--locked",
        "--quiet",
    ]
    return subprocess.run(command + list(args)).returncode == 0


def main():
    manifest = HERE / "Cargo.toml"
    features = sorted(tomllib.loads(manifest.read_text())["features"])
    failed = []
    for feature in features:
        targets = (
            ["--lib", "--tests"]
            if feature in LIBRARY_TESTS
            else ["--lib", "--bins", "--examples"]
        )
        if not check(manifest, "--features", feature, *targets):
            failed.append(f"runtime protocols with {feature}")
    if not check(READY_GATE, "--tests"):
        failed.append("ready gate")
    with tempfile.TemporaryDirectory(prefix="hew-proof-hosts-") as out:
        for source in STANDALONE:
            command = ["rustc", "--edition", "2021", "--crate-type", "lib"]
            command += ["--emit", "metadata", "--cap-lints", "allow", "--out-dir", out]
            if subprocess.run(command + [str(source)]).returncode:
                failed.append(str(source.relative_to(HERE.parents[1])))
    for name in failed:
        print(f"Proof host does not compile: {name}")
    if failed:
        raise SystemExit(1)


if __name__ == "__main__":
    main()
