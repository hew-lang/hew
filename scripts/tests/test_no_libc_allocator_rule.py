#!/usr/bin/env python3
"""Counterfactuals for the no-libc-allocator-in-runtime ast-grep rule."""

from __future__ import annotations

import json
import subprocess
import sys
import tempfile
from pathlib import Path


ROOT = Path(__file__).resolve().parents[2]
RULE = ROOT / "rules/rust/hygiene/no-libc-allocator-in-runtime.yml"
AST_GREP = ROOT / ".ast-grep/tool/bin/ast-grep"


def findings(
    source: str, rel_path: str = "runtime/hew-runtime/src/sample.rs"
) -> list[dict[str, object]]:
    with tempfile.TemporaryDirectory(prefix="hew-no-libc-alloc-") as temp:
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
            raise SystemExit(f"no-libc-allocator rule failed closed:\n{result.stderr}")
        return [json.loads(line) for line in result.stdout.splitlines() if line]


def main() -> None:
    global AST_GREP
    if len(sys.argv) > 1:
        AST_GREP = Path(sys.argv[1]).resolve()

    red = findings(
        "use libc::malloc;\n"
        "pub unsafe fn bad(p: *mut libc::c_void) {\n"
        "    let a = libc::malloc(16);\n"
        "    let b = libc::calloc(1, 16);\n"
        "    let c = libc::realloc(a, 32);\n"
        "    libc::free(b);\n"
        "    libc::free(c);\n"
        "}\n"
    )
    if len(red) != 6:
        raise SystemExit(
            f"no-libc-allocator counterfactual found {len(red)}, want 6: {red}"
        )

    red_std = findings(
        "pub unsafe fn bad() { let _ = libc::malloc(8); }\n",
        rel_path="runtime/hew-std/src/sample.rs",
    )
    if len(red_std) != 1:
        raise SystemExit(
            f"no-libc-allocator hew-std counterfactual found {len(red_std)}, want 1"
        )

    green = findings(
        "// Never call libc::malloc or libc::free; use buf_alloc / buf_free.\n"
        "pub unsafe fn good(n: usize) -> *mut u8 {\n"
        "    let p = crate::mem::buf_alloc(n);\n"
        "    crate::mem::buf_free(p);\n"
        "    core::ptr::null_mut()\n"
        "}\n"
        "#[cfg(test)]\n"
        "mod tests {\n"
        "    fn probe() { let _ = unsafe { libc::malloc(1) }; }\n"
        "}\n"
    )
    if green:
        raise SystemExit(f"no-libc-allocator false positive: {green}")

    print("no-libc-allocator-in-runtime counterfactuals: PASS")


if __name__ == "__main__":
    main()
