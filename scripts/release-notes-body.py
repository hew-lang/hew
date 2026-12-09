#!/usr/bin/env python3
"""Print docs/releases/<tag>.md as a GitHub release body.

The notes link to other repository files with relative paths, which resolve
when the file is read in the repository but not on a release page. This
rewrites each relative Markdown link, image and reference definition to an
absolute URL:

- a link to an earlier release's notes goes to that release's page;
- an image goes to the raw file at REF;
- any other link goes to the file at REF.

Fenced code blocks, inline code spans, in-page anchors and absolute URLs are
left unchanged, as is a path that leaves the repository.

Usage: scripts/release-notes-body.py TAG [REF]
  REF   the commit, branch or tag that file links point at; defaults to TAG.
        Pass main when refreshing an older release whose linked files were
        corrected after it was tagged, and run it from an up-to-date main
        checkout: the notes are read from the working tree.
  The repository is $GH_REPO, or hew-lang/hew.
"""

from __future__ import annotations

import os
import posixpath
import re
import sys
from pathlib import Path

ROOT = Path(__file__).resolve().parents[1]
NOTES_DIR = "docs/releases"

# Link text may wrap lines and hold one level of brackets, as in `a[0]`.
_TEXT = r"(?:[^\[\]]|\[[^\[\]]*\])*"
# A destination is <...> or a run without spaces, then an optional title.
_DEST = r"(?:<[^<>\n]*>|[^\s()<>]+)"
_TITLE = r"(?:\s+(?:\"[^\"\n]*\"|'[^'\n]*'|\([^()\n]*\)))?"
INLINE = re.compile(
    r"(?P<bang>!?)(?P<open>\[" + _TEXT + r"\]\(\s*)"
    r"(?P<dest>" + _DEST + r")(?P<rest>" + _TITLE + r"\s*\))"
)
REFERENCE = re.compile(
    r"^(?P<open> {0,3}\[[^\]\n]+\]:[ \t]*)(?P<dest>" + _DEST + r")", re.MULTILINE
)
CODE_SPAN = re.compile(r"(`+)(?:(?!\1)[\s\S])*?\1")
FENCE = re.compile(r"^ {0,3}(?P<marker>`{3,}|~{3,})(?P<info>.*)$")
RELEASE_NOTES = re.compile(
    r"^docs/releases/v(?P<version>\d+\.\d+\.\d+(?:-[0-9A-Za-z.-]+)?)\.md$"
)
SCHEME = re.compile(r"^[a-z][a-z0-9+.-]*:", re.IGNORECASE)


def version_key(version: str) -> tuple:
    core, _, pre = version.partition("-")
    numbers = tuple(int(part) for part in core.split("."))
    if not pre:
        return (numbers, 1, ())
    parts = tuple(
        (0, int(part), "") if part.isdigit() else (1, 0, part)
        for part in pre.split(".")
    )
    return (numbers, 0, parts)


def absolute(target: str, *, image: bool, tag: str, ref: str, repo: str) -> str:
    bracketed = target.startswith("<") and target.endswith(">")
    raw = target[1:-1] if bracketed else target
    if not raw or raw.startswith("#") or SCHEME.match(raw):
        return target
    path, _, anchor = raw.partition("#")
    if path.startswith("/"):
        resolved = posixpath.normpath(path.lstrip("/"))
    else:
        resolved = posixpath.normpath(posixpath.join(NOTES_DIR, path))
    if resolved in (".", "..") or resolved.startswith("../"):
        return target
    linked = RELEASE_NOTES.match(resolved)
    current = RELEASE_NOTES.match(f"{NOTES_DIR}/{tag}.md")
    if (
        linked
        and current
        and not anchor
        and not image
        and version_key(linked["version"]) < version_key(current["version"])
    ):
        # An earlier release exists by now; a later one may not yet.
        url = f"https://github.com/{repo}/releases/tag/v{linked['version']}"
    else:
        kind = "raw" if image else "blob"
        url = f"https://github.com/{repo}/{kind}/{ref}/{resolved}"
        if anchor:
            url = f"{url}#{anchor}"
    return f"<{url}>" if bracketed else url


def _rewrite_prose(text: str, tag: str, ref: str, repo: str) -> str:
    spans: list[str] = []

    def mask(match: re.Match[str]) -> str:
        spans.append(match.group(0))
        return f"\x00{len(spans) - 1}\x00"

    def inline(match: re.Match[str]) -> str:
        image = bool(match["bang"])
        dest = absolute(match["dest"], image=image, tag=tag, ref=ref, repo=repo)
        return match["bang"] + match["open"] + dest + match["rest"]

    def reference(match: re.Match[str]) -> str:
        dest = absolute(match["dest"], image=False, tag=tag, ref=ref, repo=repo)
        return match["open"] + dest

    masked = CODE_SPAN.sub(mask, text)
    masked = INLINE.sub(inline, masked)
    masked = REFERENCE.sub(reference, masked)
    return re.sub(r"\x00(\d+)\x00", lambda m: spans[int(m.group(1))], masked)


def render(text: str, tag: str, ref: str, repo: str) -> str:
    out: list[str] = []
    prose: list[str] = []
    fence: str | None = None
    for line in text.splitlines(keepends=True):
        marker = FENCE.match(line.rstrip("\r\n"))
        if fence is None:
            if marker:
                out.append(_rewrite_prose("".join(prose), tag, ref, repo))
                prose = []
                fence = marker["marker"]
                out.append(line)
            else:
                prose.append(line)
            continue
        out.append(line)
        if (
            marker
            and marker["marker"][0] == fence[0]
            and len(marker["marker"]) >= len(fence)
            and not marker["info"].strip()
        ):
            fence = None
    out.append(_rewrite_prose("".join(prose), tag, ref, repo))
    return "".join(out)


def main(argv: list[str]) -> int:
    if len(argv) not in (2, 3):
        print(__doc__.strip(), file=sys.stderr)
        return 2
    tag = argv[1]
    ref = argv[2] if len(argv) == 3 else tag
    repo = os.environ.get("GH_REPO") or "hew-lang/hew"
    notes = ROOT / NOTES_DIR / f"{tag}.md"
    sys.stdout.write(render(notes.read_text(), tag, ref, repo))
    return 0


if __name__ == "__main__":
    sys.exit(main(sys.argv))
