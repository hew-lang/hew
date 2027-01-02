#!/usr/bin/env python3
"""Run the pre-push preflight in a scratch repository and check which commits
it holds to COMMIT_STYLE.md: those a pull request to the branch the work
started from would add, whether that is main or a release's fix branch."""

from __future__ import annotations

import os
from pathlib import Path
import shutil
import subprocess
import tempfile
import unittest

ROOT = Path(__file__).resolve().parents[2]
GOOD = "docs: note a step\n"
BAD = "docs: note a step\n\nCo-Authored-By: Codex <codex@openai.com>\n"
ZERO = "0" * 40


@unittest.skipIf(os.name == "nt", "the preflight is a Bash script")
class PrePushBaseTests(unittest.TestCase):
    def setUp(self) -> None:
        temp = tempfile.TemporaryDirectory()
        self.addCleanup(temp.cleanup)
        self.repo = Path(temp.name) / "repo"
        stubs = Path(temp.name) / "bin"
        stubs.mkdir()
        # The preflight's later checks need the workspace; these runs only
        # concern the commit messages, so the tools they call succeed quietly.
        for tool in ("cargo", "make"):
            stub = stubs / tool
            stub.write_text("#!/bin/sh\nexit 0\n")
            stub.chmod(0o755)
        # `gh` answers the open pull request's base and title, when there is one.
        self.pull_request = Path(temp.name) / "pull-request"
        gh = stubs / "gh"
        gh.write_text(
            f'#!/bin/sh\n[ -f "{self.pull_request}" ] || exit 1\ncat "{self.pull_request}"\n'
        )
        gh.chmod(0o755)
        self.serial = 0
        self.env = os.environ | {
            "PATH": f"{stubs}{os.pathsep}{os.environ['PATH']}",
            "GIT_CONFIG_GLOBAL": os.devnull,
            "GIT_CONFIG_NOSYSTEM": "1",
            "GIT_AUTHOR_NAME": "Hew",
            "GIT_AUTHOR_EMAIL": "hew@example.invalid",
            "GIT_COMMITTER_NAME": "Hew",
            "GIT_COMMITTER_EMAIL": "hew@example.invalid",
        }
        self.git("init", "-q", "-b", "main", str(self.repo))
        for rel in ("scripts/pre-push-ci-preflight.sh", "scripts/check-commit-msg.py"):
            (self.repo / rel).parent.mkdir(parents=True, exist_ok=True)
            shutil.copy2(ROOT / rel, self.repo / rel)
        (self.repo / "dev/hew-testutil/src").mkdir(parents=True)
        (self.repo / "dev/hew-testutil/src/push_plan.rs").write_text("")
        self.git("add", "-A")
        self.commit(GOOD)

    def git(self, *args: str) -> str:
        cwd = self.repo if self.repo.exists() else None
        return subprocess.run(
            ["git", *args],
            cwd=cwd,
            env=self.env,
            check=True,
            capture_output=True,
            text=True,
        ).stdout.strip()

    def commit(self, message: str) -> str:
        # Distinct dates keep two branches' identical commits apart.
        self.serial += 1
        stamp = f"@{1_700_000_000 + self.serial} +0000"
        self.env["GIT_AUTHOR_DATE"] = self.env["GIT_COMMITTER_DATE"] = stamp
        self.git("commit", "-q", "--allow-empty", "-m", message)
        return self.git("rev-parse", "HEAD")

    def publish(self, branch: str) -> None:
        self.git("update-ref", f"refs/remotes/origin/{branch}", "HEAD")

    def open_pull_request(self, base: str) -> None:
        self.pull_request.write_text(f"{base}\tdocs: note a step\n")

    def push(self) -> subprocess.CompletedProcess[str]:
        head = self.git("rev-parse", "HEAD")
        return subprocess.run(
            ["bash", "scripts/pre-push-ci-preflight.sh"],
            cwd=self.repo,
            env=self.env,
            capture_output=True,
            text=True,
            input=f"refs/heads/work {head} refs/heads/work {ZERO}\n",
        )

    def fix_branch_with_published_bad_commit(self) -> None:
        self.publish("main")
        self.git("switch", "-q", "-c", "v0.15.0-fixes")
        self.commit(GOOD)
        self.commit(BAD)
        self.publish("v0.15.0-fixes")
        self.git("switch", "-q", "-c", "work")

    def test_published_history_of_a_fix_branch_is_not_checked_again(self) -> None:
        self.fix_branch_with_published_bad_commit()
        self.commit(GOOD)
        result = self.push()
        self.assertEqual(result.returncode, 0, result.stderr)
        self.assertIn("since origin/v0.15.0-fixes (", result.stderr)

    def test_a_new_bad_commit_on_a_fix_branch_fails(self) -> None:
        self.fix_branch_with_published_bad_commit()
        self.commit(GOOD)
        bad = self.commit(BAD)
        result = self.push()
        self.assertNotEqual(result.returncode, 0)
        self.assertIn(bad[:10], result.stderr)

    def test_a_bad_commit_on_a_branch_from_main_fails(self) -> None:
        self.publish("main")
        self.git("switch", "-q", "-c", "v0.15.0-fixes")
        self.commit(GOOD)
        self.publish("v0.15.0-fixes")
        self.git("switch", "-q", "main")
        self.git("switch", "-q", "-c", "work")
        bad = self.commit(BAD)
        result = self.push()
        self.assertNotEqual(result.returncode, 0)
        self.assertIn(bad[:10], result.stderr)
        self.assertIn("since origin/main (", result.stderr)

    def test_a_pull_request_into_main_from_a_fix_tip_checks_the_fix_commits(
        self,
    ) -> None:
        self.fix_branch_with_published_bad_commit()
        self.git("switch", "-q", "main")
        self.commit(GOOD)
        self.publish("main")
        self.git("switch", "-q", "work")
        self.open_pull_request("main")
        result = self.push()
        self.assertNotEqual(result.returncode, 0)
        self.assertIn("since origin/main (", result.stderr)

    def test_a_branch_from_main_merging_a_fix_branch_checks_its_commits(
        self,
    ) -> None:
        self.fix_branch_with_published_bad_commit()
        self.commit(GOOD)
        self.publish("v0.15.0-fixes")
        self.git("switch", "-q", "main")
        self.commit(GOOD)
        self.publish("main")
        self.git("switch", "-q", "-c", "back", "main")
        self.git("merge", "-q", "--no-ff", "-m", GOOD, "v0.15.0-fixes")
        self.commit(GOOD)
        result = self.push()
        self.assertNotEqual(result.returncode, 0)
        self.assertIn("since origin/main (", result.stderr)

    def test_a_pull_request_into_a_fix_branch_uses_its_base(self) -> None:
        self.fix_branch_with_published_bad_commit()
        self.commit(GOOD)
        self.open_pull_request("v0.15.0-fixes")
        result = self.push()
        self.assertEqual(result.returncode, 0, result.stderr)
        self.assertIn("since origin/v0.15.0-fixes (", result.stderr)

    def test_main_wins_a_tie(self) -> None:
        self.publish("main")
        self.publish("v0.15.0-fixes")
        self.git("switch", "-q", "-c", "work")
        self.commit(GOOD)
        result = self.push()
        self.assertEqual(result.returncode, 0, result.stderr)
        self.assertIn("since origin/main (", result.stderr)

    def test_a_missing_main_still_fails(self) -> None:
        self.publish("v0.15.0-fixes")
        self.git("switch", "-q", "-c", "work")
        self.commit(GOOD)
        result = self.push()
        self.assertNotEqual(result.returncode, 0)
        self.assertIn("no origin/main", result.stderr)


if __name__ == "__main__":
    unittest.main()
