#!/usr/bin/env python3
"""Verify checked-in editor syntax files match docs/syntax-data.json."""

from __future__ import annotations

import os
import subprocess
import sys
from pathlib import Path

ROOT = Path(__file__).resolve().parent.parent


def run(cmd: list[str], env: dict[str, str] | None = None) -> None:
    result = subprocess.run(
        cmd, cwd=ROOT, env=env, check=False, capture_output=True, text=True
    )
    if result.returncode != 0:
        detail = (result.stderr or result.stdout).strip()
        raise RuntimeError(f"{' '.join(cmd)} failed:\n{detail}")


def main() -> int:
    errors: list[str] = []

    # 1. Emacs mode generated tables
    emacs = subprocess.run(
        [sys.executable, str(ROOT / "scripts/gen-emacs-mode.py"), "--check"],
        cwd=ROOT,
        check=False,
        capture_output=True,
        text=True,
    )
    if emacs.returncode != 0:
        errors.append((emacs.stderr or emacs.stdout).strip())

    # 2. Nano and Sublime/TextMate grammars generated from docs/syntax-data.json
    dist_dir = ROOT / "dist"
    dist_existed = dist_dir.exists()
    nano_out = dist_dir / "hew.nanorc"
    tm_out = dist_dir / "hew.tmLanguage.json"
    try:
        run(["node", "tools/downstream/generate-nano.mjs"])
        env = os.environ.copy()
        env["HEW_TEXTMATE_TEMPLATE"] = str(ROOT / "editors/sublime/Hew.tmLanguage.json")
        run(["node", "tools/downstream/generate-tmgrammar.mjs"], env=env)

        for generated, checked_in in (
            (nano_out, ROOT / "editors/nano/hew.nanorc"),
            (tm_out, ROOT / "editors/sublime/Hew.tmLanguage.json"),
        ):
            if generated.read_text(encoding="utf-8") != checked_in.read_text(
                encoding="utf-8"
            ):
                errors.append(
                    f"{checked_in.relative_to(ROOT)} is stale; run `make editor-syntax`"
                )
    except RuntimeError as exc:
        errors.append(str(exc))
    finally:
        for path in (nano_out, tm_out):
            if path.exists():
                path.unlink()
        if not dist_existed and dist_dir.exists():
            try:
                dist_dir.rmdir()
            except OSError:
                pass

    if errors:
        for err in errors:
            print(f"ERROR: {err}", file=sys.stderr)
        return 1

    print("editor-syntax-check: PASS (emacs, nano, sublime)")
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
