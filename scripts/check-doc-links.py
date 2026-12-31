#!/usr/bin/env python3
"""Check that relative links in tracked Markdown files resolve.

A link to a file must name a path that exists in the checkout. A link with a
fragment into a Markdown file must name one of that file's headings or HTML
anchors, using GitHub's heading slugs. Links inside fenced code blocks and
inline code spans, and vendored files, are ignored.
"""

from __future__ import annotations

import re
import subprocess
import sys
from pathlib import Path

LINK = re.compile(
    r"!?\[(?:[^\[\]]|\[[^\]]*\])*\]\(\s*<?([^)\s>]+)>?(?:\s+\"[^\"]*\")?\s*\)"
)
REFERENCE = re.compile(r"^\s{0,3}\[[^\]]+\]:\s+<?(\S+?)>?(?:\s+.*)?$")
HEADING = re.compile(r"^\s{0,3}(#{1,6})\s+(.*?)\s*#*\s*$")
HTML_ANCHOR = re.compile(r"<a\s+[^>]*(?:name|id)=\"([^\"]+)\"", re.IGNORECASE)
HTML_ID = re.compile(r"\bid=\"([^\"]+)\"")
FENCE = re.compile(r"^\s{0,3}(`{3,}|~{3,})")
CODE_SPAN = re.compile(r"(`+)(?:(?!\n\s*\n).)+?\1", re.DOTALL)
SCHEME = re.compile(r"^[A-Za-z][A-Za-z0-9+.-]*:")


def github_slug(text: str) -> str:
    text = re.sub(r"<[^>]+>", "", text)
    text = re.sub(r"\[([^\]]*)\]\([^)]*\)", r"\1", text)
    text = text.replace("`", "").strip().lower()
    text = re.sub(r"[^\w\- ]", "", text)
    return text.replace(" ", "-")


def prose_lines(path: Path):
    fence: str | None = None
    for number, line in enumerate(
        path.read_text(encoding="utf-8", errors="replace").splitlines(), 1
    ):
        match = FENCE.match(line)
        if match:
            marker = match.group(1)
            if fence is None:
                fence = marker[0] * len(marker)
            elif marker.startswith(fence):
                fence = None
            continue
        if fence is None:
            yield number, line


_anchor_cache: dict[Path, set[str]] = {}


def anchors(path: Path) -> set[str]:
    cached = _anchor_cache.get(path)
    if cached is not None:
        return cached
    found: set[str] = set()
    seen: dict[str, int] = {}
    for _, line in prose_lines(path):
        heading = HEADING.match(line)
        if heading:
            slug = github_slug(heading.group(2))
            count = seen.get(slug, 0)
            seen[slug] = count + 1
            found.add(slug if count == 0 else f"{slug}-{count}")
        found.update(HTML_ANCHOR.findall(line))
        found.update(HTML_ID.findall(line))
    _anchor_cache[path] = found
    return found


def targets(path: Path):
    """Yield (line number, target) for each link, including links that wrap."""
    lines = dict(prose_lines(path))
    total = max(lines, default=0)
    # Blank fenced lines so offsets still map to line numbers.
    text = "\n".join(lines.get(number, "") for number in range(1, total + 1))
    starts = [0]
    for offset, char in enumerate(text):
        if char == "\n":
            starts.append(offset + 1)

    def line_of(offset: int) -> int:
        low, high = 0, len(starts) - 1
        while low < high:
            middle = (low + high + 1) // 2
            if starts[middle] <= offset:
                low = middle
            else:
                high = middle - 1
        return low + 1

    for number, line in lines.items():
        reference = REFERENCE.match(line)
        if reference:
            yield number, reference.group(1)
    # Code spans become placeholder text of the same length, keeping offsets.
    stripped = CODE_SPAN.sub(lambda match: re.sub(r"[^\n]", "x", match.group(0)), text)
    for match in LINK.finditer(stripped):
        yield line_of(match.start()), match.group(1)


def check(root: Path, files: list[Path]) -> list[str]:
    problems: list[str] = []
    for source in files:
        for number, target in targets(source):
            if SCHEME.match(target) or target.startswith("/"):
                continue
            path_part, _, fragment = target.partition("#")
            where = f"{source.relative_to(root).as_posix()}:{number}"
            destination = (source.parent / path_part).resolve() if path_part else source
            try:
                destination.relative_to(root)
            except ValueError:
                problems.append(
                    f"{where}: {target} leaves the repository; use an absolute URL"
                )
                continue
            if not destination.exists():
                problems.append(f"{where}: {target} does not exist")
                continue
            if fragment and destination.suffix == ".md" and destination.is_file():
                if fragment.lower() not in anchors(destination):
                    name = destination.relative_to(root).as_posix()
                    problems.append(f"{where}: {target} names no heading in {name}")
    return problems


def tracked_markdown(root: Path) -> list[Path]:
    listing = subprocess.run(
        ["git", "-C", str(root), "ls-files", "-z", "--", "*.md", ":!:vendor/**"],
        check=True,
        capture_output=True,
    ).stdout.decode()
    # Unstaged deletions remain in the index. Check links to those paths
    # from surviving documents, but only read sources in the working tree.
    return [
        root / name for name in listing.split("\0") if name and (root / name).is_file()
    ]


def main(argv: list[str]) -> int:
    root = Path(argv[1] if len(argv) > 1 else ".").resolve()
    problems = check(root, tracked_markdown(root))
    for problem in problems:
        print(problem)
    if problems:
        print(f"{len(problems)} broken Markdown link(s)", file=sys.stderr)
        return 1
    return 0


if __name__ == "__main__":
    sys.exit(main(sys.argv))
