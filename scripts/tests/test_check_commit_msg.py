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
        "feat(types): tighten check\n\nCo-Authored-By: Claude <noreply@anthropic.com>\n",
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
    assert mod.validate_title("fix(parser): ask Claude to fix the parser")
    assert mod.validate_title("   ")


def test_pr_commits_json_reports_each_bad_commit() -> None:
    import json
    import tempfile

    commits = [
        {"sha": "a" * 40, "commit": {"message": "docs(spec): fix a typo\n"}},
        {
            "sha": "b" * 40,
            "commit": {
                "message": "fix(cli): stop a crash\n\nWhy.\n\n"
                "Co-Authored-By: Claude <noreply@anthropic.com>\n"
            },
        },
    ]
    with tempfile.TemporaryDirectory() as tmp:
        path = Path(tmp) / "commits.json"
        path.write_text(json.dumps(commits), encoding="utf-8")
        errors = mod.validate_pr_commits(path)
        assert errors and all(e.startswith("bbbbbbbbbb: ") for e in errors), errors
        assert mod.main(["--pr-commits", str(path)]) == 1
        path.write_text(json.dumps(commits[:1]), encoding="utf-8")
        assert mod.main(["--pr-commits", str(path)]) == 0


def main() -> None:
    test_valid_messages_pass()
    test_invalid_headers_fail()
    test_public_hygiene_leaks_fail()
    test_multi_scope_header_passes()
    test_pr_title_checks_header_and_hygiene_only()
    test_pr_commits_json_reports_each_bad_commit()
    print("commit message lint counterfactual tests: PASS")


if __name__ == "__main__":
    main()
