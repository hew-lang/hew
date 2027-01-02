#!/usr/bin/env python3
"""Counterfactuals for the ty-var-constructed-post-inference ast-grep rule."""

from __future__ import annotations

import json
import subprocess
import sys
import tempfile
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
RULE = ROOT / "rules/rust/fail-closed/ty-var-constructed-post-inference.yml"
AST_GREP = ROOT / ".ast-grep/tool/bin/ast-grep"


def findings(source: str, rel_path: str) -> list[dict[str, object]]:
    with tempfile.TemporaryDirectory(prefix="hew-ty-var-") as temp:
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
                f"ty-var-constructed-post-inference rule failed closed:\n{result.stderr}"
            )
        return [json.loads(line) for line in result.stdout.splitlines() if line]


def main() -> None:
    global AST_GREP
    if len(sys.argv) > 1:
        AST_GREP = Path(sys.argv[1]).resolve()

    red = findings(
        "fn bad(v: u32) -> Ty {\n"
        "    let _ = hew_types::Ty::Var(v);\n"
        "    Ty::Var(v)\n"
        "}\n",
        rel_path="compiler/hew-sir/src/sample.rs",
    )
    if len(red) != 2:
        raise SystemExit(
            f"ty-var-constructed-post-inference counterfactual found {len(red)}, want 2: {red}"
        )

    green_justified = findings(
        "fn probe(v: u32) -> Ty {\n"
        "    // JUSTIFIED: round-trip diagnostic test helper\n"
        "    Ty::Var(v)\n"
        "}\n",
        rel_path="compiler/hew-hir/src/sample.rs",
    )
    if green_justified:
        raise SystemExit(
            f"ty-var-constructed-post-inference false positive on JUSTIFIED line: {green_justified}"
        )

    green_pattern_match = findings(
        "fn inspect(ty: Ty) -> bool {\n    matches!(ty, Ty::Var(_))\n}\n",
        rel_path="compiler/hew-mir/src/sample.rs",
    )
    if green_pattern_match:
        raise SystemExit(
            f"ty-var-constructed-post-inference false positive on pattern match: {green_pattern_match}"
        )

    print("ty-var-constructed-post-inference counterfactuals: PASS")


if __name__ == "__main__":
    main()
