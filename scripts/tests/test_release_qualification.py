#!/usr/bin/env python3
"""Exercise release qualification guards and candidate tagging without network access."""

from __future__ import annotations

import importlib.util
import os
from pathlib import Path
import subprocess
import tempfile
import textwrap
import unittest
from unittest.mock import patch


ROOT = Path(__file__).resolve().parents[2]
WORKFLOW = (ROOT / ".github/workflows/release-gate.yml").read_text()
RUNBOOK = (ROOT / "docs/release-runbook.md").read_text()
WORKFLOW_SHA = "a" * 40
spec = importlib.util.spec_from_file_location(
    "qualification", ROOT / "scripts/check-release-qualification.py"
)
qualification = importlib.util.module_from_spec(spec)
spec.loader.exec_module(qualification)


def step_script(name: str) -> str:
    step = WORKFLOW.split(f"      - name: {name}\n", 1)[1]
    script = step.split("        run: |\n", 1)[1]
    lines = []
    for line in script.splitlines():
        if line and not line.startswith("          "):
            break
        lines.append(line)
    return textwrap.dedent("\n".join(lines)) + "\n"


def run_bash(
    script: str, cwd: Path, env: dict[str, str]
) -> subprocess.CompletedProcess[str]:
    return subprocess.run(
        ["bash", "-c", script], cwd=cwd, env=env, text=True, capture_output=True
    )


def registry_keys(*keys: str) -> str:
    return "".join(f'    "SHA256:{key * 43}",\n' for key in keys)


class QualificationInputs(unittest.TestCase):
    def test_linux_qualification_requires_the_complete_matrix(self) -> None:
        guard = step_script("Require every Linux aarch64 partition")
        with tempfile.TemporaryDirectory() as tmp:
            for result in ("success", "failure", "skipped", "cancelled", ""):
                with self.subTest(result=result):
                    run = run_bash(guard, Path(tmp), dict(os.environ, RESULT=result))
                    self.assertEqual(
                        run.returncode == 0, result == "success", run.stderr
                    )

    def resolve(
        self, source: str = "", platforms: str = ""
    ) -> tuple[subprocess.CompletedProcess[str], str]:
        with tempfile.TemporaryDirectory() as tmp:
            output = Path(tmp) / "output"
            output.touch()
            env = dict(
                os.environ,
                GITHUB_SHA=WORKFLOW_SHA,
                GITHUB_OUTPUT=str(output),
                REQUESTED_SOURCE_SHA=source,
                REQUESTED_PLATFORMS=platforms,
            )
            result = run_bash(
                step_script("Resolve qualification inputs"), Path(tmp), env
            )
            return result, output.read_text()

    def test_defaults_qualify_event_commit_on_all_platforms(self) -> None:
        result, output = self.resolve()
        self.assertEqual(result.returncode, 0, result.stderr)
        self.assertEqual(output, f"source_sha={WORKFLOW_SHA}\nplatforms=all\n")

    def test_resume_preserves_the_requested_candidate(self) -> None:
        source = "b" * 40
        result, output = self.resolve(source, "windows-x86_64")
        self.assertEqual(result.returncode, 0, result.stderr)
        self.assertEqual(output, f"source_sha={source}\nplatforms=windows-x86_64\n")

    def test_freebsd_subset_preserves_the_requested_candidate(self) -> None:
        source = "b" * 40
        result, output = self.resolve(source, "freebsd-x86_64")
        self.assertEqual(result.returncode, 0, result.stderr)
        self.assertEqual(output, f"source_sha={source}\nplatforms=freebsd-x86_64\n")

    def test_debugger_only_preserves_the_requested_candidate(self) -> None:
        source = "b" * 40
        result, output = self.resolve(source, "windows-debugger")
        self.assertEqual(result.returncode, 0, result.stderr)
        self.assertEqual(output, f"source_sha={source}\nplatforms=windows-debugger\n")

    def test_invalid_source_has_no_executable_job_outputs(self) -> None:
        for source in [
            "main",
            "a" * 39,
            "a" * 41,
            "A" * 40,
            "a" * 40 + "\nplatforms=all",
            "$(exit 0)",
        ]:
            with self.subTest(source=source):
                result, output = self.resolve(source)
                self.assertNotEqual(result.returncode, 0)
                self.assertEqual(output, "")

    def test_unknown_scope_has_no_executable_job_outputs(self) -> None:
        result, output = self.resolve(platforms="windows-x86_64\nsource_sha=main")
        self.assertNotEqual(result.returncode, 0)
        self.assertEqual(output, "")


class PublishedEvidence(unittest.TestCase):
    """Use the standard branch-push path without a network or a signing key."""

    def setUp(self):
        self.sha = "b" * 40
        self.asan = {"name": "Run ASan hard gate", "conclusion": "success"}
        self.gate = {
            "path": ".github/workflows/release-gate.yml",
            "head_sha": self.sha,
            "event": "push",
            "head_branch": "release/1.2.3",
            "html_url": "gate",
        }
        self.dry = dict(self.gate, path=".github/workflows/release.yml", html_url="dry")
        self.ci = dict(self.gate, path=".github/workflows/ci.yml", html_url="ci")
        self.shard = {"name": "Workspace nextest (1/8)", "conclusion": "success"}
        self.ci_jobs = [
            {"name": name, "conclusion": "success"}
            for name in (
                "Clippy & format",
                "Build tooling and checker tests",
                "Test plan",
                "Build & test (Linux)",
            )
        ] + [self.shard]
        for number, job in enumerate(self.ci_jobs):
            job["html_url"] = (
                f"https://github.com/hew-lang/hew/actions/runs/103/job/{number}"
            )
        self.version = "1.2.3"
        self.ledger = "# suite\tplatforms\tid\texpect\tissue\treason\n"
        self.jobs = [
            {
                "name": "Release Gate — Identity and dependencies",
                "conclusion": "success",
            },
            {
                "name": "Release Gate — Sanitizers",
                "conclusion": "success",
                "steps": [self.asan],
            },
            {"name": "Release Gate — Linux aarch64", "conclusion": "success"},
            {
                "name": "Release Gate — macOS aarch64",
                "conclusion": None,
                "status": "queued",
            },
        ]
        self.assets = {"name": "release-assets", "conclusion": "success"}

    def check(self):
        answers = [
            self.gate,
            {"total_count": len(self.jobs), "jobs": self.jobs},
            self.dry,
            {"total_count": 1, "jobs": [self.assets]},
            self.ci,
            {"total_count": len(self.ci_jobs), "jobs": self.ci_jobs},
        ]
        with (
            patch.object(qualification, "api", side_effect=answers),
            patch.object(qualification, "ledger", return_value=self.ledger),
            patch.object(qualification, "version", return_value=self.version),
            patch(
                "sys.argv",
                ["check-release-qualification.py", self.sha, "101", "102", "103"],
            ),
            patch("builtins.print") as report,
        ):
            qualification.main()
        return report

    def test_secondary_job_is_reported_but_does_not_decide_primary_results(self):
        report = self.check()
        report.assert_any_call("  Release Gate — macOS aarch64: queued")
        report.assert_called_with("qualified")

    def test_final_minor_release_needs_every_platform(self):
        self.version = "1.3.0"
        with self.assertRaises(SystemExit) as refusal:
            self.check()
        self.assertEqual(
            str(refusal.exception),
            "not qualified: Release Gate — macOS aarch64 (pending), "
            "Release Gate — Windows x86_64 (not started), "
            "Release Gate — FreeBSD x86_64 (not started), "
            "Release Gate — FreeBSD aarch64 (not started)",
        )
        self.jobs[3:] = [
            {"name": name, "conclusion": "success"} for name in qualification.SECONDARY
        ]
        self.check().assert_called_with("qualified")
        for index in range(3, len(self.jobs)):
            job = self.jobs[index]
            with (
                self.subTest(name=job["name"]),
                patch.dict(job, conclusion="failure"),
                self.assertRaisesRegex(SystemExit, job["name"]),
            ):
                self.check()

    def test_candidates_and_patches_do_not_need_every_platform(self):
        for version in ("1.3.0-rc1", "1.3.1"):
            with self.subTest(version=version):
                self.version = version
                self.check().assert_called_with("qualified")

    def test_workflow_has_every_job_the_check_names(self):
        for name in qualification.PRIMARY + qualification.SECONDARY:
            self.assertEqual(WORKFLOW.count(f"    name: {name}\n"), 1, name)

    def test_every_missing_requirement_is_named_at_once(self):
        self.jobs[2].update(conclusion=None, status="in_progress")
        self.assets["conclusion"] = "failure"
        with self.assertRaises(SystemExit) as refusal:
            self.check()
        self.assertEqual(
            str(refusal.exception),
            "not qualified: Release Gate — Linux aarch64 (pending), "
            "release-assets (failure)",
        )

    def test_linux_needs_every_job_of_a_complete_run(self):
        for state in (None, "skipped", "cancelled", "failure"):
            with (
                self.subTest(state=state),
                self.assertRaisesRegex(SystemExit, "Workspace nextest"),
            ):
                self.shard.update(conclusion=state, status="in_progress")
                self.check()

    def test_linux_accepts_only_a_skip_of_the_pull_request_proofs(self):
        ci = (ROOT / ".github/workflows/ci.yml").read_text()
        name = qualification.PULL_REQUEST_PROOFS
        self.assertEqual(ci.count(f"    name: {name}\n"), 1)
        proofs = dict(self.shard, name=name, conclusion="skipped")
        self.ci_jobs.append(proofs)
        self.check().assert_called_with("qualified")
        for state in (None, "cancelled", "failure"):
            with (
                self.subTest(state=state),
                self.assertRaisesRegex(SystemExit, name),
            ):
                proofs.update(conclusion=state, status="in_progress")
                self.check()

    def test_linux_ignores_the_report_of_another_run(self):
        report = {
            "name": "Compiled Hew Test Results",
            "conclusion": "failure",
            "html_url": "https://github.com/hew-lang/hew/runs/7",
        }
        self.ci_jobs.append(report)
        self.check().assert_called_with("qualified")
        # The job that writes this run's own report still decides.
        self.ci_jobs[3]["conclusion"] = "failure"
        with self.assertRaisesRegex(SystemExit, "Build & test"):
            self.check()
        self.ci_jobs[3]["conclusion"] = "success"
        report["html_url"] = "https://github.com/hew-lang/hew/actions/runs/103/job/7"
        with self.assertRaisesRegex(SystemExit, "Compiled Hew Test Results"):
            self.check()

    def test_linux_needs_a_push_of_the_candidate(self):
        for key, value in (
            ("event", "pull_request"),
            ("head_sha", "c" * 40),
            ("head_branch", "main"),
        ):
            with (
                self.subTest(key=key),
                self.assertRaisesRegex(SystemExit, "ci branch push"),
                patch.dict(self.ci, {key: value}),
            ):
                self.check()

    def test_linux_needs_the_required_jobs(self):
        self.ci_jobs[:] = [self.shard]
        with self.assertRaisesRegex(SystemExit, "Clippy & format"):
            self.check()

    def test_linux_accepts_no_expected_failure(self):
        row = "nextest\t{}\tcrate::test\tfail\t#1\treason\n"
        header = self.ledger
        for platforms in ("*", "linux", "macos,linux"):
            self.ledger = header + row.format(platforms)
            with (
                self.subTest(platforms=platforms),
                self.assertRaisesRegex(SystemExit, "crate::test"),
            ):
                self.check()
        self.ledger = header + row.format("macos,windows")
        self.check()

    def test_requires_executed_asan_step(self):
        self.asan["conclusion"] = "skipped"
        with self.assertRaisesRegex(SystemExit, "ASan"):
            self.check()

    def test_requires_packaging_proof_from_the_same_candidate(self):
        self.dry["head_sha"] = "c" * 40
        with self.assertRaisesRegex(SystemExit, "branch push"):
            self.check()
        self.dry["head_sha"] = self.sha
        self.assets["conclusion"] = "skipped"
        with self.assertRaisesRegex(SystemExit, "release-assets"):
            self.check()

    def test_rejects_dispatch_with_unknown_source_or_a_different_workflow(self):
        for key, value in (("event", "workflow_dispatch"), ("path", self.dry["path"])):
            with (
                self.subTest(key=key),
                self.assertRaisesRegex(SystemExit, "branch push"),
            ):
                with patch.dict(self.gate, {key: value}):
                    self.check()


class CandidateGuards(unittest.TestCase):
    def setUp(self) -> None:
        self.temporary = tempfile.TemporaryDirectory()
        self.root = Path(self.temporary.name)
        self.repo = self.root / "candidate"
        self.remote = self.root / "remote.git"
        self.repo.mkdir()
        # Fixture commits must not invoke the developer's hooks or signing agent.
        self.env = dict(
            os.environ,
            GIT_CONFIG_GLOBAL=os.devnull,
            GIT_CONFIG_NOSYSTEM="1",
            GIT_AUTHOR_NAME="Release Test",
            GIT_AUTHOR_EMAIL="release@example.invalid",
            GIT_COMMITTER_NAME="Release Test",
            GIT_COMMITTER_EMAIL="release@example.invalid",
        )
        self.git("init", "-q", "-b", "main")
        files = {
            "Cargo.toml": '[workspace.package]\nversion = "1.2.3"\n',
            "web/hew-browser-compiler/package.json": '{"version":"1.2.3"}\n',
            "web/hew-wasm-host/package.json": '{"version":"1.2.3"}\n',
            "docs/syntax-data.json": '{"version":"1.2.3"}\n',
            "docs/releases/v1.2.3.md": "Release notes\n",
            "changes/README.md": "# Change entries\n",
            "BREAKING.md": "# Breaking changes\n\n## Hew 1.2.3\n\nNo breaking changes.\n",
            "tools/hew-pkg/src/trust.rs": registry_keys("a", "b"),
        }
        for name, content in files.items():
            path = self.repo / name
            path.parent.mkdir(parents=True, exist_ok=True)
            path.write_text(content)
        script = self.repo / "scripts/release-identity.sh"
        script.parent.mkdir()
        script.write_bytes((ROOT / "scripts/release-identity.sh").read_bytes())
        script.chmod(0o755)
        self.git("add", ".")
        self.git("commit", "-qm", "base")
        self.base = self.git("rev-parse", "HEAD").stdout.strip()
        self.git("switch", "-qc", "release/v1.2.3")
        (self.repo / "candidate.txt").write_text("qualified candidate\n")
        self.git("add", ".")
        self.git("commit", "-qm", "candidate")
        self.candidate = self.git("rev-parse", "HEAD").stdout.strip()
        self.git("switch", "-q", "main")
        (self.repo / "main.txt").write_text("later development\n")
        self.git("add", ".")
        self.git("commit", "-qm", "later main")
        self.unmerged_main = self.git("rev-parse", "HEAD").stdout.strip()
        self.git("merge", "--no-ff", "-qm", "merge candidate", "release/v1.2.3")
        self.git("init", "--bare", "-q", str(self.remote))
        self.git("remote", "add", "origin", str(self.remote))
        self.git("push", "-q", "origin", "main")
        self.git("switch", "-q", "--detach", self.candidate)
        self.env.update(
            SOURCE_SHA=self.candidate,
            WORKFLOW_SHA=WORKFLOW_SHA,
            PLATFORMS="windows-x86_64",
            BRANCH="main",
            GITHUB_STEP_SUMMARY=str(self.root / "summary"),
            release_sha=self.candidate,
        )

    def tearDown(self) -> None:
        self.temporary.cleanup()

    def git(self, *args: str) -> subprocess.CompletedProcess[str]:
        return subprocess.run(
            ["git", *args],
            cwd=self.repo,
            env=self.env,
            check=True,
            text=True,
            capture_output=True,
        )

    def identity(self, **env: str) -> subprocess.CompletedProcess[str]:
        return run_bash(
            step_script("Check release identity"), self.repo, dict(self.env, **env)
        )

    def tagging(self, **env: str) -> subprocess.CompletedProcess[str]:
        phase = RUNBOOK.split("## Phase 5", 1)[1]
        guards = phase.split("```bash\n", 1)[1].split("```", 1)[0]
        return run_bash(guards, self.repo, dict(self.env, **env))

    def test_identity_records_actual_source_workflow_and_partial_scope(self) -> None:
        result = self.identity()
        self.assertEqual(result.returncode, 0, result.stdout + result.stderr)
        summary = (self.root / "summary").read_text()
        for value in [
            self.candidate,
            WORKFLOW_SHA,
            "windows-x86_64",
        ]:
            self.assertIn(value, summary)

    def test_debugger_only_is_not_platform_qualification(self) -> None:
        result = self.identity(PLATFORMS="windows-debugger")
        self.assertEqual(result.returncode, 0, result.stdout + result.stderr)
        summary = (self.root / "summary").read_text()
        self.assertIn(self.candidate, summary)
        self.assertIn("not Windows platform or release qualification", summary)

    def test_identity_rejects_a_different_checkout(self) -> None:
        result = self.identity(SOURCE_SHA=self.base)
        self.assertNotEqual(result.returncode, 0)
        self.assertFalse((self.root / "summary").exists())

    def test_identity_rejects_mismatched_release_branch_version(self) -> None:
        result = self.identity(BRANCH="release/v2.0.0")
        self.assertNotEqual(result.returncode, 0)

    def release_identity(
        self, breaking: str, **env: str
    ) -> subprocess.CompletedProcess[str]:
        (self.repo / "BREAKING.md").write_text(breaking)
        run_env = {k: v for k, v in self.env.items() if k != "RELEASE_NOTES_OPTIONAL"}
        return subprocess.run(
            ["bash", "scripts/release-identity.sh"],
            cwd=self.repo,
            env=dict(run_env, **env),
            text=True,
            capture_output=True,
        )

    def test_identity_refuses_uncollected_change_entries(self) -> None:
        (self.repo / "changes/format.md").write_text("### Fixed\n\n- One.\n")
        released = "## Hew 1.2.3\n"
        result = self.release_identity(released)
        self.assertNotEqual(result.returncode, 0)
        self.assertIn("changes/format.md", result.stderr)
        result = self.release_identity(released, RELEASE_NOTES_OPTIONAL="1")
        self.assertEqual(result.returncode, 0, result.stderr)

    def test_identity_requires_the_registry_key_and_its_spare(self) -> None:
        keys = self.repo / "tools/hew-pkg/src/trust.rs"
        released = "## Hew 1.2.3\n"
        for text in (
            registry_keys("a"),
            registry_keys("a", "a"),
            registry_keys("a") + '    "SHA256:spare",\n',
        ):
            keys.write_text(text)
            result = self.release_identity(released)
            self.assertNotEqual(result.returncode, 0, text)
            self.assertIn("lists 1 different official registry keys", result.stderr)
        result = self.release_identity(released, RELEASE_NOTES_OPTIONAL="1")
        self.assertEqual(result.returncode, 0, result.stderr)

    def test_identity_requires_a_breaking_changes_section(self) -> None:
        result = self.release_identity("# Breaking changes\n\n## Hew 1.2.2\n")
        self.assertNotEqual(result.returncode, 0)
        self.assertIn("## Hew 1.2.3", result.stderr)

    def test_identity_refuses_an_unreleased_breaking_section(self) -> None:
        result = self.release_identity(
            "# Breaking changes\n\n## Unreleased\n\n- change\n\n## Hew 1.2.3\n"
        )
        self.assertNotEqual(result.returncode, 0)
        self.assertIn("Unreleased", result.stderr)

    def test_identity_refuses_a_bracketed_unreleased_section(self) -> None:
        result = self.release_identity(
            "# Breaking changes\n\n## [Unreleased]\n\n## Hew 1.2.3\n"
        )
        self.assertNotEqual(result.returncode, 0)

    def test_identity_reads_long_migration_guides(self) -> None:
        history = "older migration details\n" * 65536
        result = self.release_identity("## Hew 1.2.3\r\n" + history)
        self.assertEqual(result.returncode, 0, result.stderr)
        result = self.release_identity("## [Unreleased]\r\n## Hew 1.2.3\r\n" + history)
        self.assertNotEqual(result.returncode, 0)
        self.assertIn("Unreleased", result.stderr)

    def test_identity_accepts_a_crlf_release_section(self) -> None:
        result = self.release_identity("# Breaking changes\r\n\r\n## Hew 1.2.3\r\n")
        self.assertEqual(result.returncode, 0, result.stderr)

    def test_identity_dry_run_warns_about_breaking_changes(self) -> None:
        result = self.release_identity(
            "# Breaking changes\n", RELEASE_NOTES_OPTIONAL="1"
        )
        self.assertEqual(result.returncode, 0, result.stderr)
        self.assertIn("::warning::", result.stderr)

    def test_tagging_accepts_recorded_candidate_with_deleted_remote_release_branch(
        self,
    ) -> None:
        self.assertEqual(
            self.git("ls-remote", "origin", "refs/heads/release/v1.2.3").stdout, ""
        )
        result = self.tagging()
        self.assertEqual(result.returncode, 0, result.stdout + result.stderr)
        self.assertEqual(self.git("rev-parse", "HEAD").stdout.strip(), self.candidate)
        self.assertNotEqual(
            self.git("rev-parse", "origin/main").stdout.strip(), self.candidate
        )

    def test_tagging_rejects_unrecorded_or_invalid_candidate(self) -> None:
        for value in ["", "main"]:
            with self.subTest(value=value):
                self.assertNotEqual(self.tagging(release_sha=value).returncode, 0)

    def test_tagging_rejects_current_main_instead_of_recorded_candidate(self) -> None:
        self.git("switch", "-q", "main")
        self.assertNotEqual(self.tagging().returncode, 0)

    def test_tagging_rejects_dirty_candidate(self) -> None:
        (self.repo / "candidate.txt").write_text("unqualified change\n")
        self.assertNotEqual(self.tagging().returncode, 0)

    def test_tagging_rejects_candidate_absent_from_main(self) -> None:
        subprocess.run(
            [
                "git",
                "--git-dir",
                str(self.remote),
                "update-ref",
                "refs/heads/main",
                self.unmerged_main,
            ],
            env=self.env,
            check=True,
            text=True,
            capture_output=True,
        )
        self.assertNotEqual(self.tagging().returncode, 0)

    def push_ref(self, name: str, sha: str) -> None:
        subprocess.run(
            ["git", "--git-dir", str(self.remote), "update-ref", name, sha],
            env=self.env,
            check=True,
            text=True,
            capture_output=True,
        )

    def fix_branch_tagging(self) -> subprocess.CompletedProcess[str]:
        return self.tagging(release_base="v1.2.3-fixes")

    def test_tagging_from_a_fix_branch_accepts_the_release_branch_tip(self) -> None:
        self.push_ref("refs/heads/v1.2.3-fixes", self.base)
        self.push_ref("refs/heads/release/v1.2.3", self.candidate)
        result = self.fix_branch_tagging()
        self.assertEqual(result.returncode, 0, result.stdout + result.stderr)

    def test_tagging_from_a_fix_branch_needs_the_release_branch(self) -> None:
        self.push_ref("refs/heads/v1.2.3-fixes", self.base)
        self.assertNotEqual(self.fix_branch_tagging().returncode, 0)

    def test_tagging_from_a_fix_branch_rejects_a_moved_release_branch(self) -> None:
        self.push_ref("refs/heads/v1.2.3-fixes", self.base)
        self.push_ref("refs/heads/release/v1.2.3", self.unmerged_main)
        self.assertNotEqual(self.fix_branch_tagging().returncode, 0)

    def test_tagging_from_a_fix_branch_rejects_a_candidate_behind_it(self) -> None:
        self.push_ref("refs/heads/v1.2.3-fixes", self.unmerged_main)
        self.push_ref("refs/heads/release/v1.2.3", self.candidate)
        self.assertNotEqual(self.fix_branch_tagging().returncode, 0)


if __name__ == "__main__":
    unittest.main()
