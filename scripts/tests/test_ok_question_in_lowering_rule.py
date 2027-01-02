#!/usr/bin/env python3
"""Counterfactuals for the ok-question-in-lowering ast-grep rule."""

from __future__ import annotations

import json
import subprocess
import sys
import tempfile
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
RULE = ROOT / "rules/rust/fail-closed/ok-question-in-lowering.yml"
AST_GREP = ROOT / ".ast-grep/tool/bin/ast-grep"


def findings(source: str, rel_path: str) -> list[dict[str, object]]:
    with tempfile.TemporaryDirectory(prefix="hew-ok-q-") as temp:
        root = Path(temp)
        target = root / rel_path
        target.parent.mkdir(parents=True)
        target.write_text(source, encoding="utf-8")
        result = subprocess.run(
            [
                str(AST_GREP),
                "scan",
                "--rule",
                str(RULE),
                "--json=stream",
                str(Path(rel_path).parent),
            ],
            cwd=root,
            check=False,
            capture_output=True,
            text=True,
        )
        if result.returncode not in (0, 1):
            raise SystemExit(
                f"ok-question-in-lowering rule failed closed:\n{result.stderr}"
            )
        return [json.loads(line) for line in result.stdout.splitlines() if line]


def main() -> None:
    global AST_GREP
    if len(sys.argv) > 1:
        AST_GREP = Path(sys.argv[1]).resolve()

    red = findings(
        "fn lower(x: Result<i32, &str>) -> Option<i32> {\n"
        "    let v = x.ok()?;\n"
        "    Some(v)\n"
        "}\n",
        rel_path="compiler/hew-hir/src/sample.rs",
    )
    if len(red) != 1:
        raise SystemExit(
            f"ok-question-in-lowering counterfactual found {len(red)}, want 1: {red}"
        )

    green_justified = findings(
        "fn parse_helper(x: Result<i32, &str>) -> Option<i32> {\n"
        "    // JUSTIFIED: pure probe returns None on non-integer text\n"
        "    let v = x.ok()?;\n"
        "    Some(v)\n"
        "}\n",
        rel_path="compiler/hew-mir/src/sample.rs",
    )
    if green_justified:
        raise SystemExit(
            f"ok-question-in-lowering false positive on JUSTIFIED line: {green_justified}"
        )

    green_other_crate = findings(
        "fn helper(x: Result<i32, &str>) -> Option<i32> { Some(x.ok()?) }\n",
        rel_path="tools/hew-cli/src/sample.rs",
    )
    if green_other_crate:
        raise SystemExit(
            f"ok-question-in-lowering matched outside lowering crates: {green_other_crate}"
        )

    print("ok-question-in-lowering counterfactuals: PASS")


if __name__ == "__main__":
    main()
