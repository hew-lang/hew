#!/usr/bin/env python3
"""Counterfactuals for the no-new-copy-predicate ast-grep rule."""

from __future__ import annotations

import json
import subprocess
import sys
import tempfile
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
RULE = ROOT / "rules/rust/authority/no-new-copy-predicate.yml"
AST_GREP = ROOT / ".ast-grep/tool/bin/ast-grep"


def findings(source: str, rel_path: str) -> list[dict[str, object]]:
    with tempfile.TemporaryDirectory(prefix="hew-copy-pred-") as temp:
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
                f"no-new-copy-predicate rule failed closed:\n{result.stderr}"
            )
        return [json.loads(line) for line in result.stdout.splitlines() if line]


def main() -> None:
    global AST_GREP
    if len(sys.argv) > 1:
        AST_GREP = Path(sys.argv[1]).resolve()

    red = findings(
        "fn is_copy(ty: i32) -> bool { ty == 0 }\n"
        "pub(crate) fn ty_owns_heap<T>(_t: &T) -> bool { false }\n",
        rel_path="compiler/hew-sir/src/sample.rs",
    )
    if len(red) != 2:
        raise SystemExit(
            f"no-new-copy-predicate counterfactual found {len(red)}, want 2: {red}"
        )

    green_hew_types = findings(
        "pub fn is_copy(ty: i32) -> bool { ty == 0 }\n"
        "pub fn owns_heap(ty: i32) -> bool { ty != 0 }\n",
        rel_path="compiler/hew-types/src/sample.rs",
    )
    if green_hew_types:
        raise SystemExit(
            f"no-new-copy-predicate false positive in hew-types: {green_hew_types}"
        )

    green_non_bool = findings(
        "fn classify_is_copy(ty: i32) -> i32 { ty }\n"
        "fn check_value(ty: i32) -> bool { ty == 0 }\n",
        rel_path="compiler/hew-mir/src/sample.rs",
    )
    if green_non_bool:
        raise SystemExit(
            f"no-new-copy-predicate false positive on non-matching fn: {green_non_bool}"
        )

    print("no-new-copy-predicate counterfactuals: PASS")


if __name__ == "__main__":
    main()
