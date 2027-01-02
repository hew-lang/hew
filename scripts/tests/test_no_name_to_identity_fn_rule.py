#!/usr/bin/env python3
"""Counterfactuals for the no-name-to-identity-fn authority rule.

Identity-authority batch (plans/identity-authority-final.md section 4.2).
"""

from __future__ import annotations

import json
import subprocess
import sys
import tempfile
from pathlib import Path


ROOT = Path(__file__).resolve().parents[2]
RULE = ROOT / "rules/rust/authority/no-name-to-identity-fn.yml"
AST_GREP = ROOT / ".ast-grep/tool/bin/ast-grep"


def findings(
    source: str, path: str = "compiler/hew-types/src/type_facts.rs"
) -> list[dict[str, object]]:
    with tempfile.TemporaryDirectory(prefix="hew-name-to-identity-") as temp:
        root = Path(temp)
        target = root / path
        target.parent.mkdir(parents=True)
        target.write_text(source, encoding="utf-8")
        result = subprocess.run(
            [
                str(AST_GREP),
                "scan",
                "--rule",
                str(RULE),
                "--json=stream",
                "compiler/hew-types/src",
            ],
            cwd=root,
            check=False,
            capture_output=True,
            text=True,
        )
        if result.returncode not in (0, 1):
            raise SystemExit(
                f"no-name-to-identity-fn rule failed closed:\n{result.stderr}"
            )
        return [json.loads(line) for line in result.stdout.splitlines() if line]


def main() -> None:
    global AST_GREP
    if len(sys.argv) > 1:
        AST_GREP = Path(sys.argv[1]).resolve()

    red = findings("fn lookup_type_def(name: &str) -> Option<TypeDef> { None }\n")
    if len(red) != 1:
        raise SystemExit(
            f"no-name-to-identity-fn counterfactual found {len(red)}, want 1: {red}"
        )

    green = findings("fn lookup_type_def(id: NominalId) -> Option<TypeDef> { None }\n")
    if green:
        raise SystemExit(f"id-keyed lookup counterfactual was flagged: {green}")

    lexical = findings(
        "fn lookup_type_def(name: &str) -> Option<TypeDef> { None }\n",
        "compiler/hew-types/src/check/scope.rs",
    )
    if lexical:
        raise SystemExit(f"lexical source resolution was flagged: {lexical}")

    print("no-name-to-identity-fn counterfactuals: PASS")


if __name__ == "__main__":
    main()
