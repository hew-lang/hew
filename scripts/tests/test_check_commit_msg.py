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


def main() -> None:
    test_valid_messages_pass()
    test_invalid_headers_fail()
    test_public_hygiene_leaks_fail()
    print("commit message lint counterfactual tests: PASS")


if __name__ == "__main__":
    main()
