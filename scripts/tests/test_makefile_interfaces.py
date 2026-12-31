#!/usr/bin/env python3
"""Regression coverage for tracked-shell discovery and failure propagation."""

from __future__ import annotations

import contextlib
import importlib.util
import os
import shlex
import shutil
import subprocess
import sys
import tempfile
from pathlib import Path
from unittest import mock


ROOT = Path(__file__).resolve().parents[2]


def gnu_make() -> str:
    make = os.environ.get("MAKE")
    if make:
        return make
    if sys.platform.startswith("freebsd"):
        return shutil.which("gmake") or "gmake"
    return "make"


def load(name: str, path: Path):
    spec = importlib.util.spec_from_file_location(name, path)
    assert spec is not None and spec.loader is not None
    module = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(module)
    return module


shell_lint = load("shell_script_lint", ROOT / "scripts" / "shell-script-lint.py")


def test_make_help_renders_the_current_target_index() -> None:
    result = subprocess.run(
        [gnu_make(), "--no-print-directory", "help"],
        cwd=ROOT,
        capture_output=True,
        text=True,
        check=True,
    )
    assert "make all " in result.stdout, result.stdout
    assert "make hew-debug " in result.stdout, result.stdout
    assert "make prove-runtime " in result.stdout, result.stdout


def test_make_help_refuses_an_annotation_without_a_section() -> None:
    make_help = load("make_help", ROOT / "scripts" / "make-help.py")
    try:
        make_help.entries("all: ## Build: everything\nstray: ## no section here\n")
    except ValueError as error:
        assert "Makefile:2" in str(error), error
    else:
        raise AssertionError("an annotation without a section was accepted")


@contextlib.contextmanager
def with_shellcheck_or_stub():
    if shutil.which("shellcheck") is not None:
        yield
        return
    real_run = subprocess.run

    def fake_run(args, *popenargs, **kwargs):
        if args and args[0] == "shellcheck":
            return subprocess.CompletedProcess(args, 0)
        return real_run(args, *popenargs, **kwargs)

    with (
        mock.patch.object(
            shell_lint.shutil, "which", return_value="/usr/bin/shellcheck"
        ),
        mock.patch.object(shell_lint.subprocess, "run", side_effect=fake_run),
    ):
        yield


def test_spaced_cargo_target_dir_stays_one_word() -> None:
    env = dict(os.environ)
    env["CARGO_TARGET_DIR"] = "target/two qzwords"
    env.setdefault("HOST_TRIPLE", "x86_64-unknown-linux-gnu")
    env.pop("XTASK_BIN", None)
    targets = ["test-artifacts", "core-acceptance", "core-safety", "core-races", "asan"]
    result = subprocess.run(
        [gnu_make(), "--no-print-directory", "-n", *targets],
        cwd=ROOT,
        env=env,
        capture_output=True,
        text=True,
        check=True,
    )
    commands = result.stdout.replace("\\\n", " ").splitlines()
    words = [w for line in commands for w in shlex.split(line, comments=True)]
    split = [w for w in words if "qzwords" in w and "two qzwords" not in w]
    assert any("two qzwords" in w for w in words), result.stdout
    assert not split, split


def test_shell_lint_discovers_tracked_nested_scripts_only() -> None:
    with tempfile.TemporaryDirectory() as tmp:
        root = Path(tmp)
        subprocess.run(["git", "init", "-q"], cwd=root, check=True)
        tracked = (
            ".github/scripts/download.sh",
            "examples/demo/run.sh",
            "installers/install.sh",
            "scripts/lib/nested.sh",
            "scripts/top.sh",
            "tests/package-install/run.sh",
        )
        for name in tracked:
            path = root / name
            path.parent.mkdir(parents=True, exist_ok=True)
            path.write_text("#!/bin/sh\ntrue\n")
        (root / "scripts" / "untracked.sh").write_text("if broken\n")
        subprocess.run(["git", "add", *tracked], cwd=root, check=True)
        assert shell_lint.tracked_shell_scripts(root) == tracked
        with with_shellcheck_or_stub():
            assert shell_lint.check(root) == 0


def test_tracked_nested_syntax_error_fails_shell_lint() -> None:
    with tempfile.TemporaryDirectory() as tmp:
        root = Path(tmp)
        subprocess.run(["git", "init", "-q"], cwd=root, check=True)
        (root / "scripts" / "lib").mkdir(parents=True)
        (root / "scripts" / "lib" / "broken.sh").write_text("#!/bin/sh\nif broken\n")
        subprocess.run(["git", "add", "scripts/lib/broken.sh"], cwd=root, check=True)
        assert shell_lint.check(root) != 0


def test_posix_installer_rejects_bash_syntax() -> None:
    with tempfile.TemporaryDirectory() as tmp:
        root = Path(tmp)
        subprocess.run(["git", "init", "-q"], cwd=root, check=True)
        installer = root / "install.sh"
        installer.write_text("#!/bin/sh\nvalues=(one two)\n")
        subprocess.run(["git", "add", "install.sh"], cwd=root, check=True)
        assert shell_lint.check(root) != 0
        installer.write_text(
            "#!/usr/bin/env bash\nvalues=(one two)\nprintf '%s\\n' \"${values[@]}\"\n"
        )
        with with_shellcheck_or_stub():
            assert shell_lint.check(root) == 0


def tests() -> list:
    return [
        value
        for name, value in sorted(globals().items())
        if name.startswith("test_") and callable(value)
    ]


if __name__ == "__main__":
    selected = tests()
    for test in selected:
        test()
        print(f"PASS {test.__name__}")
    print(f"All {len(selected)} tests passed.")
