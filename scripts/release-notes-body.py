#!/usr/bin/env python3
"""Print docs/releases/<tag>.md as a GitHub release body.

The notes link to other repository files with relative paths, which resolve
when the file is read in the repository but not on a release page. This
rewrites each relative Markdown link to an absolute URL pinned to the tag: a
link to another release's notes goes to that release's page, and any other
link goes to the file as it was at the tag. Links in fenced code blocks and
links that are already absolute or in-page anchors are left unchanged.

Usage: scripts/release-notes-body.py TAG [REF]
  REF   the commit, branch or tag that file links point at; defaults to TAG.
        Pass main when refreshing an older release whose linked files were
        corrected after it was tagged.
  The repository is $GH_REPO, or hew-lang/hew.
"""

from __future__ import annotations

import os
import posixpath
import re
import sys
from pathlib import Path

ROOT = Path(__file__).resolve().parents[1]
LINK = re.compile(r"(!?\[[^\]\n]*\]\()([^)\s]+)(\))")
FENCE = re.compile(r"^\s*(```|~~~)")
RELEASE_NOTES = re.compile(r"^docs/releases/(v\d+\.\d+\.\d+(?:-[0-9A-Za-z.-]+)?)\.md$")


def absolute(target: str, ref: str, repo: str) -> str:
    if re.match(r"^[a-z][a-z0-9+.-]*:", target, re.IGNORECASE) or target.startswith(
        ("#", "/")
    ):
        return target
    path, _, anchor = target.partition("#")
    resolved = posixpath.normpath(posixpath.join("docs/releases", path))
    if resolved.startswith("../"):
        return target
    release = RELEASE_NOTES.match(resolved)
    if release and not anchor:
        return f"https://github.com/{repo}/releases/tag/{release.group(1)}"
    url = f"https://github.com/{repo}/blob/{ref}/{resolved}"
    return f"{url}#{anchor}" if anchor else url


def render(text: str, ref: str, repo: str) -> str:
    out = []
    fenced = False
    for line in text.splitlines(keepends=True):
        if FENCE.match(line):
            fenced = not fenced
        elif not fenced:
            line = LINK.sub(
                lambda m: m.group(1) + absolute(m.group(2), ref, repo) + m.group(3),
                line,
            )
        out.append(line)
    return "".join(out)


def main(argv: list[str]) -> int:
    if len(argv) not in (2, 3):
        print(__doc__.strip(), file=sys.stderr)
        return 2
    tag = argv[1]
    ref = argv[2] if len(argv) == 3 else tag
    repo = os.environ.get("GH_REPO") or "hew-lang/hew"
    notes = ROOT / "docs" / "releases" / f"{tag}.md"
    sys.stdout.write(render(notes.read_text(), ref, repo))
    return 0


if __name__ == "__main__":
    sys.exit(main(sys.argv))
