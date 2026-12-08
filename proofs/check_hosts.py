#!/usr/bin/env python3
"""Compile every proof host configuration against the current runtime source.

The hosts include production runtime files by path, so a moved, renamed or
newly imported item breaks them. Each feature is checked alone, as the proof
runners build it. Harnesses Kani runs exist only under `cfg(kani)`; those are
type-checked against `kani_stub`, which proves nothing. Every failure is
reported before the check fails.
"""

from pathlib import Path
import subprocess
import sys
import tempfile
import tomllib

HERE = Path(__file__).resolve().parent
ROOT = HERE.parent
PROTOCOLS = HERE / "runtime_protocols"
READY_GATE = HERE / "ready_gate/Cargo.toml"
# Kani verifies these files without Cargo.
STANDALONE = [HERE / "ready_gate/check.rs", HERE / "request_deadline/check.rs"]
sys.path.insert(0, str(PROTOCOLS))
from run import KANI, LIBRARY_TESTS  # noqa: E402


def passes(*command):
    return subprocess.run([str(part) for part in command], cwd=ROOT).returncode == 0


def cargo(command, manifest, *args):
    return passes(
        "cargo", command, "--manifest-path", manifest, "--locked", "--quiet", *args
    )


def kani_stub(out):
    """Build the stub and return the rustc flags that check code against it."""
    rustc = ("rustc", "--edition", "2021", "--out-dir", out)
    for name, kind, extern in [
        ("kani_macros", "proc-macro", ("proc_macro",)),
        ("kani", "rlib", ("kani_macros",)),
    ]:
        source = HERE / "kani_stub" / ("lib.rs" if name == "kani" else "macros.rs")
        externs = [part for crate in extern for part in ("--extern", crate)]
        if not passes(
            *rustc,
            "-L",
            out,
            "--crate-name",
            name,
            "--crate-type",
            kind,
            *externs,
            source,
        ):
            raise SystemExit("The Kani stub does not compile")
    return ["--cfg", "kani", "-L", out, "--extern", "kani"]


def main():
    manifest = PROTOCOLS / "Cargo.toml"
    features = sorted(tomllib.loads(manifest.read_text())["features"])
    failed = []
    with tempfile.TemporaryDirectory(prefix="hew-proof-hosts-") as out:
        kani = kani_stub(out)
        for feature in features:
            targets = (
                ["--lib", "--tests"]
                if feature in LIBRARY_TESTS
                else ["--lib", "--bins", "--examples"]
            )
            if not cargo("check", manifest, "--features", feature, *targets):
                failed.append(f"runtime protocols with {feature}")
            if feature in KANI and not cargo(
                "rustc",
                manifest,
                *("--features", feature, "--lib", "--profile", "check"),
                *("--", *kani),
            ):
                failed.append(f"Kani harnesses of runtime protocols with {feature}")
        if not cargo("check", READY_GATE, "--tests"):
            failed.append("ready gate")
        for source in STANDALONE:
            lib = ["--edition", "2021", "--crate-type", "lib", "--emit", "metadata"]
            if not passes(
                "rustc", *lib, "--cap-lints", "allow", "--out-dir", out, *kani, source
            ):
                failed.append(f"Kani harnesses of {source.relative_to(ROOT)}")
    for name in failed:
        print(f"Proof host does not compile: {name}")
    if failed:
        raise SystemExit(1)


if __name__ == "__main__":
    main()
