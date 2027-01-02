#!/usr/bin/env python3
"""Counterfactuals for the no-unsynchronized-env-mutation ast-grep rule."""

from __future__ import annotations

import json
import subprocess
import sys
import tempfile
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
RULE = ROOT / "rules/rust/concurrency-drop/no-unsynchronized-env-mutation.yml"
AST_GREP = ROOT / ".ast-grep/tool/bin/ast-grep"


def findings(source: str) -> list[dict[str, object]]:
    with tempfile.TemporaryDirectory(prefix="hew-env-mut-") as temp:
        root = Path(temp)
        target = root / "runtime/hew-runtime/src/sample.rs"
        target.parent.mkdir(parents=True)
        target.write_text(source, encoding="utf-8")
        result = subprocess.run(
            [
                str(AST_GREP),
                "scan",
                "--rule",
                str(RULE),
                "--json=stream",
                "runtime/hew-runtime/src",
            ],
            cwd=root,
            check=False,
            capture_output=True,
            text=True,
        )
        if result.returncode not in (0, 1):
            raise SystemExit(
                f"no-unsynchronized-env-mutation failed closed:\n{result.stderr}"
            )
        return [json.loads(line) for line in result.stdout.splitlines() if line]


def main() -> None:
    global AST_GREP
    if len(sys.argv) > 1:
        AST_GREP = Path(sys.argv[1]).resolve()

    red = findings(
        "pub fn bad() {\n"
        '    unsafe { std::env::set_var("K", "V"); }\n'
        '    unsafe { std::env::remove_var("K"); }\n'
        "}\n"
    )
    if len(red) != 2:
        raise SystemExit(f"expected 2 findings, got {len(red)}: {red}")

    green = findings(
        "pub fn good() {\n"
        "    crate::env::ENV_LOCK.access(|()| unsafe {\n"
        '        std::env::set_var("K", "V");\n'
        '        std::env::remove_var("K");\n'
        "    });\n"
        "}\n"
        "#[cfg(test)]\n"
        "mod tests {\n"
        '    fn t() { unsafe { std::env::set_var("K", "V"); } }\n'
        "}\n"
    )
    if green:
        raise SystemExit(f"unexpected false positive: {green}")

    print("no-unsynchronized-env-mutation counterfactuals: PASS")


if __name__ == "__main__":
    main()
