#!/usr/bin/env python3
"""Counterfactuals for the no-direct-env-temp-dir ast-grep rule."""

from __future__ import annotations

import json
import subprocess
import sys
import tempfile
from pathlib import Path


ROOT = Path(__file__).resolve().parents[2]
RULE = ROOT / "rules/rust/hygiene/no-direct-env-temp-dir.yml"
AST_GREP = ROOT / ".ast-grep/tool/bin/ast-grep"


def findings(
    source: str, rel_path: str = "runtime/hew-runtime/src/sample.rs"
) -> list[dict[str, object]]:
    with tempfile.TemporaryDirectory(prefix="hew-no-env-temp-dir-") as temp:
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
                f"no-direct-env-temp-dir rule failed closed:\n{result.stderr}"
            )
        return [json.loads(line) for line in result.stdout.splitlines() if line]


def main() -> None:
    global AST_GREP
    if len(sys.argv) > 1:
        AST_GREP = Path(sys.argv[1]).resolve()

    red = findings(
        "use std::env;\n"
        "pub fn bad1() -> std::path::PathBuf { std::env::temp_dir() }\n"
        "pub fn bad2() -> std::path::PathBuf { env::temp_dir() }\n"
    )
    if len(red) != 2:
        raise SystemExit(
            f"no-direct-env-temp-dir counterfactual found {len(red)}, want 2: {red}"
        )

    # The authority file itself is exempt.
    green_env = findings(
        "pub fn hew_temp_dir_impl() -> std::path::PathBuf { std::env::temp_dir() }\n",
        rel_path="runtime/hew-runtime/src/env.rs",
    )
    if green_env:
        raise SystemExit(f"runtime/hew-runtime/src/env.rs should be exempt: {green_env}")

    # Test modules are exempt.
    green_test = findings(
        "#[cfg(test)]\n"
        "mod tests {\n"
        "    #[test]\n"
        "    fn probe() { let _ = std::env::temp_dir(); }\n"
        "}\n"
    )
    if green_test:
        raise SystemExit(f"test module should be exempt: {green_test}")

    print("no-direct-env-temp-dir counterfactuals: PASS")


if __name__ == "__main__":
    main()
