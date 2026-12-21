#!/usr/bin/env python3
"""Generate or verify the syntax tables in editors/emacs/hew-mode.el.

Reads canonical keyword, type, trait and constant tables from
docs/syntax-data.json and renders the marked generated section of
editors/emacs/hew-mode.el so Emacs highlighting stays in sync with the
compiler's syntax authority.
"""

from __future__ import annotations

import json
import sys
from pathlib import Path

ROOT = Path(__file__).resolve().parent.parent
SYNTAX_DATA = ROOT / "docs" / "syntax-data.json"
EMACS_MODE = ROOT / "editors" / "emacs" / "hew-mode.el"
BEGIN = ";; BEGIN GENERATED SYNTAX TABLES\n"
END = ";; END GENERATED SYNTAX TABLES\n"


def _format_elisp_list(items: list[str], per_line: int = 8) -> str:
    lines: list[str] = []
    for idx in range(0, len(items), per_line):
        chunk = " ".join(f'"{item}"' for item in items[idx : idx + per_line])
        prefix = "  '(" if idx == 0 else "    "
        suffix = ")" if idx + per_line >= len(items) else ""
        lines.append(f"{prefix}{chunk}{suffix}")
    return "\n".join(lines)


def _dedupe(items: list[str]) -> list[str]:
    seen: set[str] = set()
    out: list[str] = []
    for item in items:
        if item not in seen:
            seen.add(item)
            out.append(item)
    return out


def render_tables(data: dict) -> str:
    kw_groups = data["keywords"]
    constants = _dedupe(
        [
            *kw_groups["logical"],
            *data["types"]["none"],
            *kw_groups["supervisor_strategy"],
            *kw_groups["restart_policy"],
            *data["contextual_positions"]["constant"],
            "coalesce",
            "fallback",
        ]
    )
    constant_set = set(constants)
    keywords = _dedupe(
        [
            *kw_groups["control_flow"],
            *kw_groups["declarations"],
            *kw_groups["pointer_mutability"],
            *kw_groups["actors"],
            *kw_groups["supervisor"],
            *kw_groups["wire"],
            *kw_groups["wire_field"],
            *kw_groups["machine"],
            *kw_groups["other"],
            *kw_groups["retired"],
        ]
    )
    keywords = [kw for kw in keywords if kw not in constant_set]
    missing = [
        kw
        for kw in data["all_keywords"]
        if kw not in set(keywords) and kw not in constant_set
    ]
    if missing:
        raise ValueError(
            f"docs/syntax-data.json all_keywords missing from rendered Emacs tables: {missing}"
        )

    types_data = data["types"]
    builtin_types = _dedupe(
        [
            *types_data["integer"],
            *types_data["float"],
            *types_data["primitive"],
            *types_data["option_result"],
            *types_data["constructors"],
            *types_data["collections"],
            *types_data["other"],
            *types_data["smart_pointers"],
            *types_data["concurrency"],
            "Self",
        ]
    )
    builtin_traits = _dedupe(list(types_data["marker_traits"]))

    return (
        ";; Generated from docs/syntax-data.json by scripts/gen-emacs-mode.py;\n"
        ";; do not edit manually — run `make editor-syntax`.\n"
        "(defconst hew-keywords\n"
        + _format_elisp_list(keywords)
        + '\n  "Hew language keywords.")\n\n'
        "(defconst hew-builtin-types\n"
        + _format_elisp_list(builtin_types)
        + '\n  "Hew built-in types.")\n\n'
        "(defconst hew-builtin-traits\n"
        + _format_elisp_list(builtin_traits)
        + '\n  "Hew built-in traits.")\n\n'
        "(defconst hew-constants\n"
        + _format_elisp_list(constants)
        + '\n  "Hew built-in constants.")\n'
    )


def render_file(source: str, data: dict) -> str:
    if BEGIN not in source or END not in source:
        raise ValueError(
            f"{EMACS_MODE} missing generated markers ({BEGIN.strip()} / {END.strip()})"
        )
    before, rest = source.split(BEGIN, 1)
    _, after = rest.split(END, 1)
    return before + BEGIN + render_tables(data) + END + after


def main(argv: list[str] | None = None) -> int:
    args = sys.argv[1:] if argv is None else argv
    if args not in ([], ["--write"], ["--check"]):
        print("usage: gen-emacs-mode.py [--write|--check]", file=sys.stderr)
        return 2
    data = json.loads(SYNTAX_DATA.read_text(encoding="utf-8"))
    current = EMACS_MODE.read_text(encoding="utf-8")
    expected = render_file(current, data)
    if "--check" in args:
        if current != expected:
            print(
                f"{EMACS_MODE.relative_to(ROOT)} is stale; run `make editor-syntax`",
                file=sys.stderr,
            )
            return 1
        return 0
    EMACS_MODE.write_text(expected, encoding="utf-8")
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
