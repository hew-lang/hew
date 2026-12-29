#!/usr/bin/env python3
"""Check that workflows pin the same tool versions as tools/toolchain.env.

tools/toolchain.env is the pin for the tools outside Cargo and LLVM that the
dev image and scripts/dev-setup.sh install. The workflows restate some of
those versions where an action input or a workflow-level env value cannot
read a file. This check fails when a restatement disagrees with the pin.
"""

from __future__ import annotations

import re
import sys
from pathlib import Path

ROOT = Path(__file__).resolve().parent.parent


def load_pins() -> dict[str, str]:
    pins = {}
    for line in (ROOT / "tools" / "toolchain.env").read_text().splitlines():
        match = re.fullmatch(r"([A-Z0-9_]+)=(\S*)", line.strip())
        if match:
            pins[match.group(1)] = match.group(2)
    return pins


def main() -> int:
    pins = load_pins()
    node_major = pins["NODE_VERSION"].split(".")[0]
    # (description, regex over workflow/action text, expected value)
    rules = [
        (
            "WASMTIME_VERSION",
            r'WASMTIME_VERSION:\s*"?([^"\s]+)"?',
            pins["WASMTIME_VERSION"],
        ),
        (
            "SHELLCHECK_VERSION",
            r'SHELLCHECK_VERSION:\s*"?([^"\s]+)"?',
            pins["SHELLCHECK_VERSION"],
        ),
        (
            "ACTIONLINT_VERSION",
            r'ACTIONLINT_VERSION:\s*"?([^"\s]+)"?',
            pins["ACTIONLINT_VERSION"],
        ),
        (
            "WASM_PACK_VERSION",
            r'WASM_PACK_VERSION:\s*"?([^"\s]+)"?',
            pins["WASM_PACK_VERSION"],
        ),
        (
            "BINARYEN_VERSION",
            r'BINARYEN_VERSION:\s*"?([^"\s]+)"?',
            pins["BINARYEN_VERSION"],
        ),
        (
            "rust nightly",
            r"\btoolchain:\s*(nightly\S*)",
            pins["RUST_NIGHTLY"],
        ),
        ("nextest", r"\bnextest@([0-9][^\s,\"']*)", pins["NEXTEST_VERSION"]),
        ("node-version", r'node-version:\s*"?([0-9]+)', node_major),
        (
            "python-version",
            r'python-version:\s*"?([0-9]+\.[0-9]+)"?',
            pins["PYTHON_VERSION"],
        ),
        (
            "cargo-deny",
            r"\bcargo-deny(?:@|\s+)([0-9]+\.[0-9]+\.[0-9]+)",
            pins["CARGO_DENY_VERSION"],
        ),
        (
            "cargo-about",
            r"(?:\bcargo-about[- ](?:v)?|EmbarkStudios/cargo-about/releases/download/)([0-9]+\.[0-9]+\.[0-9]+)",
            pins["CARGO_ABOUT_VERSION"],
        ),
        (
            "cargo-about sha256",
            r"([0-9a-f]{64})\s+\$RUNNER_TEMP/\$archive",
            pins["CARGO_ABOUT_SHA256_LINUX_X64"],
        ),
        (
            "tla2tools",
            r"tlaplus/tlaplus/releases/download/v([0-9]+\.[0-9]+\.[0-9]+)/tla2tools\.jar",
            pins["TLA2TOOLS_VERSION"],
        ),
        (
            "tla2tools sha256",
            r"([0-9a-f]{64})\s+\$RUNNER_TEMP/tla2tools\.jar",
            pins["TLA2TOOLS_SHA256"],
        ),
    ]
    errors = []
    scan_paths = sorted((ROOT / ".github").rglob("*.yml")) + [ROOT / "Makefile"]
    for path in scan_paths:
        text = path.read_text()
        for name, pattern, expected in rules:
            for match in re.finditer(pattern, text):
                if match.group(1) != expected:
                    line = text.count("\n", 0, match.start()) + 1
                    errors.append(
                        f"{path.relative_to(ROOT)}:{line}: {name} is {match.group(1)}, "
                        f"tools/toolchain.env pins {expected}"
                    )
    for error in errors:
        print(error, file=sys.stderr)
    return 1 if errors else 0


if __name__ == "__main__":
    sys.exit(main())
