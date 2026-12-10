#!/usr/bin/env python3
"""Enforce COMMIT_STYLE.md and public-history hygiene on commit messages.

Checks Conventional Commit header shape, length, imperative subject voice, and
forbids personal workstation paths, `.claude/` references, and AI agent/model
attribution in public repository history.

CI runs it on every pull request: each commit from the GitHub pull-request
commits API (`--pr-commits`), and the pull-request title (`--title`), which
becomes the squash-merge header.
"""

from __future__ import annotations

import argparse
import json
import re
import subprocess
import sys
from pathlib import Path

ALLOWED_TYPES = (
    "feat",
    "fix",
    "refactor",
    "docs",
    "test",
    "build",
    "ci",
    "chore",
    "perf",
    "revert",
)

HEADER_RE = re.compile(
    rf"^({'|'.join(ALLOWED_TYPES)})(?:\([a-z0-9_./,-]+\))?!?:\s+(.+)$"
)

BODY_REQUIRED_TYPES = {"feat", "fix", "refactor"}
PR_SUFFIX_RE = re.compile(r"\s+\(#\d+\)$")

# Common non-imperative lead verbs prohibited by COMMIT_STYLE.md.
NON_IMPERATIVE_LEADS = {
    "added",
    "adding",
    "changed",
    "changing",
    "cleaned",
    "cleaning",
    "documented",
    "documenting",
    "fixed",
    "fixing",
    "implemented",
    "implementing",
    "improved",
    "improving",
    "moved",
    "moving",
    "refactored",
    "refactoring",
    "removed",
    "removing",
    "renamed",
    "renaming",
    "replaced",
    "replacing",
    "updated",
    "updating",
}

FORBIDDEN_PATTERNS: tuple[tuple[str, re.Pattern[str]], ...] = (
    (
        "personal workstation path",
        re.compile(
            r"(?:/home/[a-zA-Z0-9._-]+/|/Users/[a-zA-Z0-9._-]+/|[A-Z]:\\(?:Users|projects)\\)"
        ),
    ),
    (
        "internal `.claude/` path reference",
        re.compile(r"(?:^|[\s(`'\"])\.claude(?:/|\b)"),
    ),
    (
        "AI attribution footer",
        re.compile(
            r"(?im)^(?:Co-Authored-By|Generated-By|Signed-off-by):.*\b(?:Claude|Anthropic|OpenAI|Codex|Gemini|Copilot|Antigravity|ChatGPT)\b"
        ),
    ),
    (
        "model or agent identity mention",
        re.compile(
            r"\b(?:Claude|Anthropic|Opus|Sonnet|Haiku|Codex|Gemini|Antigravity|GPT-[45])\b"
        ),
    ),
)

MAX_HEADER_LEN = 72


def strip_git_comments(raw: str) -> str:
    lines = []
    for line in raw.splitlines():
        if line.startswith("#"):
            continue
        lines.append(line)
    return "\n".join(lines).strip()


def validate_header(header: str) -> tuple[list[str], str | None]:
    """Validate a header line; return its violations and its commit type."""
    if header.startswith(("Merge ", 'Revert "')):
        return [], None
    match = HEADER_RE.match(header)
    if not match:
        return [
            f"header must match `<type>(<scope>): <imperative summary>` "
            f"(allowed types: {', '.join(ALLOWED_TYPES)}): {header!r}"
        ], None
    errors: list[str] = []
    summary = match.group(2)
    header_for_len = PR_SUFFIX_RE.sub("", header)
    if len(header_for_len) > MAX_HEADER_LEN:
        errors.append(
            f"header exceeds {MAX_HEADER_LEN} characters ({len(header_for_len)}): {header!r}"
        )
    if summary.endswith("."):
        errors.append(f"header summary must not end with a period: {header!r}")
    first_word = re.split(r"\s+", summary.strip(), maxsplit=1)[0].lower()
    if first_word in NON_IMPERATIVE_LEADS:
        errors.append(
            f"header summary must start with an imperative verb, not `{first_word}`: {header!r}"
        )
    return errors, match.group(1)


def validate_hygiene(text: str) -> list[str]:
    errors: list[str] = []
    for label, pattern in FORBIDDEN_PATTERNS:
        found = pattern.search(text)
        if found:
            errors.append(
                f"commit message contains forbidden {label}: {found.group(0)!r}"
            )
    return errors


def validate_title(title: str) -> list[str]:
    """Validate a pull-request title, which becomes the squash-merge header."""
    title = title.strip()
    if not title:
        return ["pull request title is empty"]
    errors, _ = validate_header(title)
    return errors + validate_hygiene(title)


def validate_message(raw: str) -> list[str]:
    """Validate a single commit message and return a list of violation descriptions."""
    text = strip_git_comments(raw)
    if not text:
        return ["commit message is empty"]

    lines = text.splitlines()
    errors, commit_type = validate_header(lines[0])
    body_lines = [ln.strip() for ln in lines[1:] if ln.strip()]
    if commit_type in BODY_REQUIRED_TYPES and not body_lines:
        errors.append(
            f"`{commit_type}` commits must include a short rationale/behavioural body (COMMIT_STYLE.md)"
        )
    return errors + validate_hygiene(text)


def validate_range(rev_range: str) -> list[str]:
    output = subprocess.check_output(
        ["git", "rev-list", rev_range],
        text=True,
    )
    errors: list[str] = []
    for sha in output.splitlines():
        if not sha:
            continue
        msg = subprocess.check_output(
            ["git", "show", "-s", "--format=%B", sha],
            text=True,
        )
        for err in validate_message(msg):
            errors.append(f"{sha[:10]}: {err}")
    return errors


def validate_pr_commits(path: Path) -> list[str]:
    """Validate commits from a GitHub `pulls/{n}/commits` JSON response."""
    commits = json.loads(path.read_text(encoding="utf-8"))
    if not isinstance(commits, list):
        return [f"{path}: expected a JSON array of pull-request commits"]
    errors: list[str] = []
    for commit in commits:
        sha = commit["sha"]
        for err in validate_message(commit["commit"]["message"]):
            errors.append(f"{sha[:10]}: {err}")
    return errors


def main(argv: list[str] | None = None) -> int:
    parser = argparse.ArgumentParser(description=__doc__)
    group = parser.add_mutually_exclusive_group(required=True)
    group.add_argument(
        "message_file", nargs="?", type=Path, help="Path to commit message file"
    )
    group.add_argument(
        "--range", dest="rev_range", help="Git revision range (e.g. origin/main..HEAD)"
    )
    group.add_argument(
        "--pr-commits",
        type=Path,
        help="GitHub pull-request commits JSON (gh api repos/O/R/pulls/N/commits)",
    )
    group.add_argument("--title", help="Pull-request title (squash-merge header)")
    args = parser.parse_args(argv)

    if args.rev_range:
        errors = validate_range(args.rev_range)
    elif args.pr_commits:
        errors = validate_pr_commits(args.pr_commits)
    elif args.title is not None:
        errors = validate_title(args.title)
    else:
        assert args.message_file is not None
        errors = validate_message(args.message_file.read_text(encoding="utf-8"))

    if errors:
        for err in errors:
            print(f"ERROR: {err}", file=sys.stderr)
        return 1
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
