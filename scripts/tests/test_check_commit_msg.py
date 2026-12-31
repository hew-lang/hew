#!/usr/bin/env python3
"""Unit and counterfactual tests for scripts/check-commit-msg.py."""

from __future__ import annotations

import importlib.util
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]


def load_module():
    spec = importlib.util.spec_from_file_location(
        "check_commit_msg",
        ROOT / "scripts/check-commit-msg.py",
    )
    assert spec is not None and spec.loader is not None
    mod = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(mod)
    return mod


mod = load_module()


def test_valid_messages_pass() -> None:
    valid = [
        "feat(parser): add entry/exit blocks for machine declarations\n\nMachine states now support entry and exit hooks.\n",
        "fix(types): reject Int alias with i64 migration hint\n\nThe checker now diagnoses removed aliases.\n",
        "fix: close spec gaps found by reading the spec against both engines (#4066)\n\nAligned both native and sandbox lowering with the spec.\n",
        "docs(spec): align wire version with envelope schema\n",
        "chore: tidy workspace lint configuration\n",
        "Merge pull request #4061 from hew-lang/example\n",
        'Revert "feat(mir): temporary shim"\n',
        "fix(cli): stop a crash\n\nWhy.\n\nCo-Authored-By: Claude <noreply@anthropic.com>\n",
        "docs: explain the limit\n\nThe runtime reserves the memory\nrequested by the program.\n",
    ]
    for msg in valid:
        assert mod.validate_message(msg) == [], (msg, mod.validate_message(msg))


def test_invalid_headers_fail() -> None:
    # Missing conventional type
    assert mod.validate_message("Update docs\n")
    # Trailing period
    errs = mod.validate_message("fix(runtime): stop leaking timers.\n")
    assert any("period" in e for e in errs), errs
    # Non-imperative lead verb
    errs = mod.validate_message("fix(runtime): fixed timer leak on shutdown\n")
    assert any("imperative" in e for e in errs), errs
    # Too long (> 72 chars)
    errs = mod.validate_message(
        "feat(compiler): " + "a" * 65 + "\n\nBody explaining change.\n"
    )
    assert any("72" in e for e in errs), errs
    # Missing body on feat/fix/refactor (recurring failure mode from blinded eval)
    errs = mod.validate_message("feat(runtime): add helper without body\n")
    assert any("body" in e for e in errs), errs


def test_public_hygiene_leaks_fail() -> None:
    leaks = [
        "fix(cli): fix path\n\nTested under /home/alice/projects/hew.\n",
        "chore: tidy rules\n\nUpdated .claude/CLAUDE.md references.\n",
        "feat(types): tighten check\n\nCo-Authored-By: Codex <codex@openai.com>\n",
        "feat(types): tighten check\n\nCo-Authored-By: Claude Opus <noreply@anthropic.com>\n",
        "fix(cli): stop a crash\n\nWhy.\n\nClaude-Session: private\n",
        "fix(cli): stop a crash\n\nSee session_01ABCDEFGHJKMNPQRSTVWXYZ.\n",
        "fix(cli): stop a crash\n\nWhy.\n\nRequested by a maintainer\n",
        "fix(runtime): tighten lock\n\nVerified by Opus review.\n",
    ]
    for msg in leaks:
        errs = mod.validate_message(msg)
        assert errs, f"expected hygiene failure for: {msg!r}"


def test_multi_scope_header_passes() -> None:
    msg = "refactor(mir,compile): centralize pointer width\n\nOne owner now.\n"
    assert mod.validate_message(msg) == [], mod.validate_message(msg)


def test_pr_title_checks_header_and_hygiene_only() -> None:
    # A title has no body, so feat/fix/refactor titles must not need one.
    assert mod.validate_title("feat(parser): add machine entry blocks") == []
    assert mod.validate_title("fix: resolve fuzz findings (#4101)") == []
    assert mod.validate_title("Fix the parser")
    assert mod.validate_title("fix(parser): fixed the parser")
    assert mod.validate_title("fix(parser): ask Opus to fix the parser")
    assert mod.validate_title("   ")


def test_pr_commits_json_reports_each_bad_commit() -> None:
    import json
    import tempfile

    commits = [
        {
            "sha": "a" * 40,
            "commit": {
                "message": "docs(spec): fix a typo\n",
                "author": {"name": "Hew Maintainer", "email": "hew@example.invalid"},
                "committer": {"name": "Hew Maintainer", "email": "hew@example.invalid"},
            },
        },
        {
            "sha": "b" * 40,
            "commit": {
                "message": "fix(cli): stop a crash\n\nWhy.\n\n"
                "Co-Authored-By: Codex <codex@openai.com>\n"
            },
        },
        {
            "sha": "c" * 40,
            "commit": {
                "message": "fix(cli): avoid crash\n\nClean commit message.\n",
                "author": {"name": "Codex", "email": "codex@openai.com"},
                "committer": {"name": "Codex", "email": "codex@openai.com"},
            },
        },
        {
            "sha": "d" * 40,
            "commit": {
                "message": "chore(deps): bump patch\n",
                "author": {
                    "name": "dependabot[bot]",
                    "email": "49699333+dependabot[bot]@users.noreply.github.com",
                },
                "committer": {"name": "GitHub", "email": "noreply@github.com"},
            },
            "author": {"login": "dependabot[bot]"},
            "committer": {"login": "web-flow"},
        },
        {
            "sha": "e" * 40,
            "commit": {
                "message": "fix(cli): avoid crash\n\nClean message.\n",
                "author": {"name": "Hew Maintainer", "email": "hew@example.invalid"},
                "committer": {"name": "Hew Maintainer", "email": "hew@example.invalid"},
            },
            "author": {"login": "copilot-swe-agent[bot]"},
        },
        {
            "sha": "f" * 40,
            "commit": {
                "message": "fix(cli): avoid crash\n\nClean message.\n",
                "author": {"name": "Claude", "email": "noreply@anthropic.com"},
                "committer": {"name": "Claude", "email": "noreply@anthropic.com"},
            },
            "author": {"login": "claude"},
            "committer": {"login": "claude"},
        },
    ]
    with tempfile.TemporaryDirectory() as tmp:
        path = Path(tmp) / "commits.json"
        path.write_text(json.dumps(commits[:2]), encoding="utf-8")
        errors = mod.validate_pr_commits(path)
        assert errors and all(e.startswith("bbbbbbbbbb: ") for e in errors), errors
        assert mod.main(["--pr-commits", str(path)]) == 1

        # Clean message with AI author/committer must fail (GitHub synthesizes Co-authored-by on squash).
        path.write_text(json.dumps([commits[2]]), encoding="utf-8")
        errors = mod.validate_pr_commits(path)
        assert any("ccccccccccc"[:10] in e and "author" in e for e in errors), errors
        assert any("ccccccccccc"[:10] in e and "committer" in e for e in errors), errors
        assert mod.main(["--pr-commits", str(path)]) == 1

        # GitHub login matching AI bot also fails.
        path.write_text(json.dumps([commits[4]]), encoding="utf-8")
        errors = mod.validate_pr_commits(path)
        assert any("eeeeeeeeee: commit author login" in e for e in errors), errors

        # Claude may author commits.
        path.write_text(json.dumps([commits[5]]), encoding="utf-8")
        assert mod.validate_pr_commits(path) == []

        # Slurped paginated response (array of pages) validates all pages.
        path.write_text(json.dumps([[commits[0]], [commits[2]]]), encoding="utf-8")
        errors = mod.validate_pr_commits(path)
        assert any(e.startswith("cccccccccc: ") for e in errors), errors

        # Concatenated raw --paginate JSON pages also parse cleanly.
        path.write_text(
            json.dumps([commits[0]]) + "\n" + json.dumps([commits[3]]),
            encoding="utf-8",
        )
        assert mod.validate_pr_commits(path) == []
        assert mod.main(["--pr-commits", str(path)]) == 0


def test_pr_body_checks_hygiene_and_attribution() -> None:
    import tempfile

    assert mod.validate_pr_body("") == []
    assert (
        mod.validate_pr_body(
            "## Why\n\n<!-- Delete this comment when filling in. -->\n\nFixes a bug.\n"
        )
        == []
    )
    assert mod.validate_pr_body("## Why\n\nClaude found this crash.\n") == []
    bad_bodies = [
        '<!-- claude-projects-attribution: {"github_login":"slepp"} -->\n\n## Why\n\nFix.\n',
        "## Why\n\nFix.\n\n---\n_Generated by [Claude Code](https://claude.ai/code)_\n",
        "## Why\n\nFix.\n\nhttps://claude.ai/code/session_01ABCDEFGHJKMNPQRSTVWXYZ\n",
        "## Why\n\nFix.\n\n_Requested by a maintainer_\n",
        "## Why\n\nTested in /home/alice/hew.\n",
    ]
    for body in bad_bodies:
        assert mod.validate_pr_body(body), f"expected PR body rejection for {body!r}"

    with tempfile.TemporaryDirectory() as tmp:
        body_file = Path(tmp) / "body.md"
        body_file.write_text(bad_bodies[0], encoding="utf-8")
        assert mod.main(["--pr-body", str(body_file)]) == 1
        body_file.write_text("## Why\n\nClean body.\n", encoding="utf-8")
        assert mod.main(["--pr-body", str(body_file)]) == 0


def main() -> None:
    test_valid_messages_pass()
    test_invalid_headers_fail()
    test_public_hygiene_leaks_fail()
    test_multi_scope_header_passes()
    test_pr_title_checks_header_and_hygiene_only()
    test_pr_commits_json_reports_each_bad_commit()
    test_pr_body_checks_hygiene_and_attribution()
    print("commit message lint counterfactual tests: PASS")


if __name__ == "__main__":
    main()
