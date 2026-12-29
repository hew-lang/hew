#!/usr/bin/env python3
"""Check the language specification's tables against the compiler.

- The reserved-keyword table in HEW-SPEC-2026 "Keywords" names exactly the
  lexer's keywords, as exported in docs/syntax-data.json.
- Every contextual identifier the lexer exports appears in the spec's
  contextual-keyword table.
- Every diagnostic code (`E_...`) that the specification, the language guide
  or the language reference names is defined somewhere in the compiler
  sources, so the documents never cite a code no build can emit.
"""

from __future__ import annotations

import json
import re
import sys
from pathlib import Path

ROOT = Path(__file__).resolve().parent.parent
SPEC = ROOT / "docs/specs/HEW-SPEC-2026.md"
SYNTAX = ROOT / "docs/syntax-data.json"
CODE_DOCS = [
    SPEC,
    ROOT / "docs/specs/HEW-STD-SPEC.md",
    ROOT / "docs/specs/HEW-DIST-SPEC.md",
    ROOT / "docs/hew-language-guide.md",
    *sorted((ROOT / "docs/language").glob("*.hew")),
    *sorted((ROOT / "docs/guides").glob("*.md")),
]
# A code the specification names in order to say it does not exist.
ABSENT_BY_DESIGN = {"E_DERIVED_TRAIT_IMPL"}
CODE = re.compile(r"\bE_[A-Z][A-Z0-9_]*[A-Z0-9]\b")


def section(text: str, start: str, end: str) -> str:
    begin = text.index(start)
    return text[begin : text.index(end, begin)]


def table_words(block: str, column: int) -> set[str]:
    words: set[str] = set()
    for line in block.splitlines():
        cells = [cell.strip() for cell in line.strip().strip("|").split("|")]
        if len(cells) <= column or set(cells[0]) <= {"-", " "}:
            continue
        words.update(re.findall(r"`([A-Za-z_]+)`", cells[column]))
    return words


def compiler_codes() -> set[str]:
    found: set[str] = set()
    for path in ROOT.glob("hew-*/src/**/*.rs"):
        found.update(CODE.findall(path.read_text(encoding="utf-8")))
    return found


def main() -> int:
    spec = SPEC.read_text(encoding="utf-8")
    syntax = json.loads(SYNTAX.read_text(encoding="utf-8"))
    errors: list[str] = []

    reserved_table = section(spec, "### Keywords", "**Contextual keywords**")
    reserved = table_words(reserved_table.split("| --- | --- |", 1)[1], 1)
    lexer = set(syntax["all_keywords"])
    for word in sorted(lexer - reserved):
        errors.append(f"keyword `{word}` is reserved by the lexer but missing from the spec's keyword table")
    for word in sorted(reserved - lexer):
        errors.append(f"spec keyword table lists `{word}`, which the lexer does not reserve")

    contextual_table = section(spec, "**Contextual keywords**", "**Words that are not keywords.**")
    contextual = table_words(contextual_table, 0)
    for word in sorted(set(syntax["contextual_identifiers"]) - contextual):
        errors.append(f"contextual keyword `{word}` is missing from the spec's contextual-keyword table")
    for word in sorted(contextual & lexer):
        errors.append(f"`{word}` is listed as contextual but the lexer reserves it")

    defined = compiler_codes()
    for path in CODE_DOCS:
        text = path.read_text(encoding="utf-8")
        for number, line in enumerate(text.splitlines(), 1):
            for code in CODE.findall(line):
                if code not in defined and code not in ABSENT_BY_DESIGN:
                    relative = path.relative_to(ROOT)
                    errors.append(f"{relative}:{number}: `{code}` is not defined by the compiler")

    for error in errors:
        print(error, file=sys.stderr)
    if errors:
        return 1
    print(f"spec tables agree with the compiler: {len(reserved)} keywords, {len(contextual)} contextual words")
    return 0


if __name__ == "__main__":
    sys.exit(main())
