#!/usr/bin/env python3
"""Exercise version identity across source worktrees and release bumps."""

from __future__ import annotations

import json
import os
import shutil
from pathlib import Path
import subprocess
import sys
import tempfile
import unittest

ROOT = Path(__file__).resolve().parents[2]


def gnu_make() -> str:
    make = os.environ.get("MAKE")
    if make:
        return make
    if sys.platform.startswith("freebsd"):
        return shutil.which("gmake") or "gmake"
    return "make"


class SharedTargetVersion(unittest.TestCase):
    def test_source_worktree_refs_and_dirty_inputs(self) -> None:
        with tempfile.TemporaryDirectory(prefix="hew-version-") as temporary:
            base = Path(temporary)
            first = base / "first source"
            second = base / "second source"
            first.mkdir()
            crate = first / "hew-compile"
            (crate / "src").mkdir(parents=True)
            (crate / "Cargo.toml").write_text(
                '[package]\nname = "hew-version-probe"\nversion = "0.6.1"\nedition = "2024"\n'
            )
            (crate / "build.rs").write_bytes(
                (ROOT / "hew-compile/build.rs").read_bytes()
            )
            (crate / "src/lib.rs").write_text(
                'pub const VERSION: &str = env!("HEW_VERSION");\n'
            )
            cli = first / "hew-cli"
            (cli / "src").mkdir(parents=True)
            (first / "Cargo.toml").write_text(
                '[workspace]\nmembers = ["hew-compile", "hew-cli"]\nresolver = "3"\n'
            )
            (cli / "Cargo.toml").write_text(
                '[package]\nname = "hew-version-cli"\nversion = "0.6.1"\nedition = "2024"\n'
                '[dependencies]\nhew-version-probe = { path = "../hew-compile" }\n'
            )
            (cli / "src/main.rs").write_text(
                'fn main() { println!("{}|{}", hew_version_probe::VERSION, include_str!("../../hew-compile/marker").trim()); }\n'
            )
            (crate / "marker").write_text("first\n")
            (first / "notes").write_text("unchanged\n")
            (first / "build-source-identity.mk").write_bytes(
                (ROOT / "scripts/build-source-identity.mk").read_bytes()
            )
            (first / "Makefile").write_text(
                'include build-source-identity.mk\nprobe:\n\tcargo run --quiet --offline $(PROBE_CARGO_FLAGS) --manifest-path hew-cli/Cargo.toml --target-dir "$(PROBE_TARGET)"\n'
            )

            def run(directory: Path, *arguments: str) -> str:
                result = subprocess.run(
                    arguments,
                    cwd=directory,
                    text=True,
                    stdout=subprocess.PIPE,
                    stderr=subprocess.PIPE,
                    timeout=60,
                )
                self.assertEqual(
                    result.returncode,
                    0,
                    f"{arguments!r}\n{result.stdout}\n{result.stderr}",
                )
                return result.stdout.strip()

            def git(directory: Path, *arguments: str) -> str:
                return run(directory, "git", *arguments)

            def commit(directory: Path, subject: str) -> None:
                git(
                    directory,
                    "-c",
                    "user.name=Test",
                    "-c",
                    "user.email=test@example.invalid",
                    "commit",
                    "--no-gpg-sign",
                    "--allow-empty",
                    "-qm",
                    subject,
                )

            git(first, "init", "--quiet", "--initial-branch=main")
            git(first, "add", ".")
            commit(first, "initial")
            git(first, "tag", "--no-sign", "v0.6.1")
            git(first, "worktree", "add", "--quiet", "-b", "second", str(second))
            (second / "hew-compile/marker").write_text("second\n")
            git(second, "add", "hew-compile/marker")
            commit(second, "second source")

            # Git checkouts have different timestamps. Keep build-script inputs
            # identical so a timestamp accident cannot conceal target reuse.
            for name in ["build.rs", "Cargo.toml"]:
                stat = (crate / name).stat()
                os.utime(
                    second / "hew-compile" / name,
                    ns=(stat.st_atime_ns, stat.st_mtime_ns),
                )

            def probe(directory: Path, expected: str, *, reused: bool = False) -> None:
                observed = run(
                    directory,
                    gnu_make(),
                    "--no-print-directory",
                    "-s",
                    "probe",
                    f"PROBE_TARGET={base / 'shared target'}",
                    *(["PROBE_CARGO_FLAGS=--message-format=json"] if reused else []),
                )
                if reused:
                    lines = observed.splitlines()
                    artifacts = [
                        message
                        for line in lines[:-1]
                        if (message := json.loads(line))["reason"]
                        == "compiler-artifact"
                    ]
                    self.assertTrue(artifacts, observed)
                    self.assertTrue(
                        all(artifact["fresh"] for artifact in artifacts), observed
                    )
                    observed = lines[-1]
                self.assertEqual(observed, expected)
                print(f"PASS {directory.name}: {observed}", flush=True)

            second_sha = git(second, "rev-parse", "--short", "HEAD")
            probe(second, f"0.6.1-dev.1+{second_sha}|second")
            # Both source trees predate the first compilation. Reuse the same
            # target when moving back to the older checkout, then forward.
            # Force the CLI source body to rebuild independently of metadata.
            os.utime(first / "hew-cli/src/main.rs", None)
            probe(first, "0.6.1|first")
            probe(second, f"0.6.1-dev.1+{second_sha}|second")
            git(second, "pack-refs", "--all", "--prune")
            commit(second, "advance active ref")
            third_sha = git(second, "rev-parse", "--short", "HEAD")
            probe(second, f"0.6.1-dev.2+{third_sha}|second")
            git(second, "checkout", "--quiet", "--detach", "HEAD~1")
            probe(second, f"0.6.1-dev.1+{second_sha}|second")
            (second / "hew-compile/marker").write_text("edited\n")
            probe(second, f"0.6.1-dev.1+{second_sha}.dirty|edited")
            git(second, "add", "hew-compile/marker")
            probe(second, f"0.6.1-dev.1+{second_sha}.dirty|edited")
            (second / "hew-compile/marker").write_text("second\n")
            git(second, "add", "hew-compile/marker")
            probe(second, f"0.6.1-dev.1+{second_sha}|second")
            (second / "notes").write_text("tracked non-Rust edit\n")
            probe(second, f"0.6.1-dev.1+{second_sha}.dirty|second")
            (second / "notes").unlink()
            probe(second, f"0.6.1-dev.1+{second_sha}.dirty|second")
            probe(second, f"0.6.1-dev.1+{second_sha}.dirty|second", reused=True)
            (second / "notes").write_text("unchanged\n")
            probe(second, f"0.6.1-dev.1+{second_sha}|second")
            probe(second, f"0.6.1-dev.1+{second_sha}|second", reused=True)
            probe(first, "0.6.1|first")

            git(second, "tag", "--no-sign", "toolchain-preview")
            git(second, "tag", "--no-sign", "v05-int-tip")

            def open_development_version(previous: str, following: str) -> str:
                for name in ["hew-compile/Cargo.toml", "hew-cli/Cargo.toml"]:
                    manifest = second / name
                    manifest.write_text(
                        manifest.read_text().replace(
                            f'version = "{previous}"', f'version = "{following}"'
                        )
                    )
                git(second, "add", "hew-compile/Cargo.toml", "hew-cli/Cargo.toml")
                commit(second, f"open development {following}")
                return git(second, "rev-parse", "--short", "HEAD")

            development_sha = open_development_version("0.6.1", "0.6.2")
            development = f"0.6.2-dev.2+{development_sha}|second"
            # Count from the last Hew release, never an unrelated toolchain tag.
            probe(second, development)

            # A tag changes identity without changing source, HEAD or the index.
            git(second, "tag", "--no-sign", "v0.6.2")
            probe(second, "0.6.2|second")
            git(second, "pack-refs", "--all", "--prune")
            probe(second, "0.6.2|second")
            git(second, "tag", "--delete", "v0.6.2")
            probe(second, development)
            git(second, "tag", "--no-sign", "v0.6.2")
            probe(second, "0.6.2|second")

            following_sha = open_development_version("0.6.2", "0.6.3")
            probe(second, f"0.6.3-dev.1+{following_sha}|second")
            probe(first, "0.6.1|first")

            shallow = base / "shallow source"
            git(
                base,
                "clone",
                "--quiet",
                "--no-local",
                "--depth",
                "1",
                "--no-tags",
                str(second),
                str(shallow),
            )
            (shallow / "portable-release-libs").mkdir()
            (shallow / "portable-release-libs/archive.a").write_bytes(b"build input")
            shallow_sha = git(shallow, "rev-parse", "--short=7", "HEAD")
            probe(shallow, f"0.6.3-dev.1+{shallow_sha}|second")
            (shallow / "notes").write_text("tracked edit\n")
            probe(shallow, f"0.6.3-dev.1+{shallow_sha}.dirty|second")
            git(shallow, "add", "notes")
            probe(shallow, f"0.6.3-dev.1+{shallow_sha}.dirty|second")

    def test_embedded_std_inventory_follows_source_root(self) -> None:
        with tempfile.TemporaryDirectory(prefix="hew-embedded-std-") as temporary:
            base = Path(temporary)
            first = base / "first source"
            second = base / "second source"
            crate = first / "hew-wasm"
            (crate / "src").mkdir(parents=True)
            (first / "std").mkdir()
            (crate / "Cargo.toml").write_text(
                '[package]\nname = "hew-embedded-std-probe"\nversion = "0.1.0"\nedition = "2024"\n'
            )
            (crate / "build.rs").write_bytes((ROOT / "hew-wasm/build.rs").read_bytes())
            (crate / "src/main.rs").write_text(
                'include!(concat!(env!("OUT_DIR"), "/std_sources.rs"));\n'
                'fn main() { for (path, text) in STD_SOURCES { println!("{path}|{}", text.trim()); } }\n'
            )
            (first / "build-source-identity.mk").write_bytes(
                (ROOT / "scripts/build-source-identity.mk").read_bytes()
            )
            (first / "Makefile").write_text(
                "include build-source-identity.mk\nprobe:\n"
                '\tcargo run --quiet --offline --manifest-path hew-wasm/Cargo.toml --target-dir "$(PROBE_TARGET)"\n'
            )
            (first / "std/first.hew").write_text("first source\n")
            shutil.copytree(first, second, copy_function=shutil.copy2)
            (second / "std/first.hew").unlink()
            (second / "std/second.hew").write_text("second source\n")

            # Both inventories predate compilation and all Rust inputs retain
            # identical timestamps. Only the exported source root changes.
            for directory, expected in [
                (second, "./std/second.hew|second source"),
                (first, "./std/first.hew|first source"),
                (second, "./std/second.hew|second source"),
            ]:
                result = subprocess.run(
                    [
                        gnu_make(),
                        "--no-print-directory",
                        "-s",
                        "probe",
                        f"PROBE_TARGET={base / 'shared target'}",
                    ],
                    cwd=directory,
                    text=True,
                    stdout=subprocess.PIPE,
                    stderr=subprocess.PIPE,
                    timeout=60,
                )
                self.assertEqual(result.returncode, 0, result.stdout + result.stderr)
                self.assertEqual(result.stdout.strip(), expected)
                print(f"PASS embedded std {directory.name}: {expected}", flush=True)


class VersionBump(unittest.TestCase):
    def test_version_dots_do_not_match_integer_digits(self) -> None:
        with tempfile.TemporaryDirectory(prefix="hew-version-bump-") as temporary:
            base = Path(temporary)
            script = base / "scripts/bump-version.sh"
            script.parent.mkdir()
            script.write_bytes((ROOT / "scripts/bump-version.sh").read_bytes())
            (base / "scripts/version-locks.py").write_text("raise SystemExit(0)\n")
            inputs = {
                "Cargo.toml": '[workspace.package]\nversion = "0.6.5"\n',
                "hew-sandbox-vm/package.json": '{"version": "0.6.5"}\n',
                "hew-sandbox-vm/package-lock.json": '{"version": "0.6.5"}\n',
                "hew-sandbox-vm/bytecode/package-v1.md": "Hew 0.6.5\n",
                "hew-sandbox-vm/test/bounds.mjs": (
                    'const version = "0.6.5";\n'
                    "const bounds = [-9223372036854775808n, 9223372036854775807n];\n"
                ),
                "hew-browser-compiler/package.json": '{"version": "0.6.5"}\n',
                "hew-wasm-host/package.json": '{"version": "0.6.5"}\n',
                "hew-browser-compiler/package-lock.json": '{"version": "0.6.5"}\n',
                "hew-wasm-host/package-lock.json": '{"version": "0.6.5"}\n',
            }
            for name, content in inputs.items():
                path = base / name
                path.parent.mkdir(parents=True, exist_ok=True)
                path.write_text(content)
            # Isolate authored text edits from dependency and baseline regeneration.
            tools = base / "bin"
            tools.mkdir()
            for name in ["cargo", "make"]:
                tool = tools / name
                tool.write_text("#!/bin/sh\nexit 0\n")
                tool.chmod(0o755)
            result = subprocess.run(
                ["bash", str(script), "0.6.6"],
                cwd=base,
                env={
                    **os.environ,
                    "MAKE": "make",
                    "PATH": str(tools) + os.pathsep + os.environ["PATH"],
                },
                text=True,
                capture_output=True,
                timeout=30,
            )
            self.assertEqual(result.returncode, 0, result.stdout + result.stderr)
            for name, content in inputs.items():
                self.assertEqual(
                    (base / name).read_text(), content.replace("0.6.5", "0.6.6"), name
                )

    def test_missing_optional_lockfile_succeeds_and_missing_required_file_preserves_cargo_toml(
        self,
    ) -> None:
        with tempfile.TemporaryDirectory(prefix="hew-version-bump-safe-") as temporary:
            base = Path(temporary)
            script = base / "scripts/bump-version.sh"
            script.parent.mkdir()
            script.write_bytes((ROOT / "scripts/bump-version.sh").read_bytes())
            (base / "scripts/version-locks.py").write_bytes(
                (ROOT / "scripts/version-locks.py").read_bytes()
            )
            tools = base / "bin"
            tools.mkdir()
            for name in ["cargo", "make"]:
                tool = tools / name
                tool.write_text("#!/bin/sh\nexit 0\n")
                tool.chmod(0o755)
            env = {
                **os.environ,
                "MAKE": "make",
                "PATH": str(tools) + os.pathsep + os.environ["PATH"],
            }
            inputs = {
                "Cargo.toml": '[workspace]\nmembers = []\n[workspace.package]\nversion = "0.6.5"\n',
                "hew-sandbox-vm/package.json": '{"version": "0.6.5"}\n',
                "hew-sandbox-vm/bytecode/package-v1.md": "Hew 0.6.5\n",
                "hew-sandbox-vm/test/bounds.mjs": 'const version = "0.6.5";\n',
                "hew-browser-compiler/package.json": '{"version": "0.6.5"}\n',
                "hew-wasm-host/package.json": '{"version": "0.6.5"}\n',
                "hew-browser-compiler/package-lock.json": '{"version": "0.6.5", "packages": {"": {"version": "0.6.5"}}}\n',
                "hew-wasm-host/package-lock.json": '{"version": "0.6.5", "packages": {"": {"version": "0.6.5"}}}\n',
            }
            for name, content in inputs.items():
                path = base / name
                path.parent.mkdir(parents=True, exist_ok=True)
                path.write_text(content)
            subprocess.run(["git", "init", "-q", str(base)], check=True)
            subprocess.run(["git", "add", "."], cwd=base, check=True)
            (base / "hew-wasm-host/package-lock.json").unlink()

            # Without optional package-lock.json on disk (even if tracked), bump-version succeeds cleanly.
            result = subprocess.run(
                ["bash", str(script), "0.6.6"],
                cwd=base,
                env=env,
                text=True,
                capture_output=True,
                timeout=30,
            )
            self.assertEqual(result.returncode, 0, result.stdout + result.stderr)
            self.assertEqual(
                (base / "Cargo.toml").read_text(),
                '[workspace]\nmembers = []\n[workspace.package]\nversion = "0.6.6"\n',
            )
            self.assertEqual(
                (base / "hew-wasm-host/package.json").read_text(),
                '{"version": "0.6.6"}\n',
            )

            # With a required manifest missing, bump-version fails without mutating Cargo.toml.
            (base / "hew-wasm-host/package.json").unlink()
            result = subprocess.run(
                ["bash", str(script), "0.6.7"],
                cwd=base,
                env=env,
                text=True,
                capture_output=True,
                timeout=30,
            )
            self.assertNotEqual(result.returncode, 0)
            self.assertIn("hew-wasm-host/package.json", result.stderr)
            self.assertEqual(
                (base / "Cargo.toml").read_text(),
                '[workspace]\nmembers = []\n[workspace.package]\nversion = "0.6.6"\n',
            )


class VersionLocks(unittest.TestCase):
    def test_discovers_local_packages_and_rejects_stale_locks(self) -> None:
        with tempfile.TemporaryDirectory(prefix="hew-version-locks-") as temporary:
            base = Path(temporary)
            (base / "scripts").mkdir()
            (base / "scripts/version-locks.py").write_bytes(
                (ROOT / "scripts/version-locks.py").read_bytes()
            )
            (base / "Cargo.toml").write_text(
                '[workspace]\nmembers = ["compiler"]\n'
                '[workspace.package]\nversion = "0.11.0-rc1"\n'
            )
            (base / "compiler").mkdir()
            (base / "compiler/Cargo.toml").write_text(
                '[package]\nname = "hew-example-compiler"\n'
            )
            (base / "nested").mkdir()
            (base / "nested/Cargo.toml").write_text('[package]\nname = "consumer"\n')
            (base / "nested/Cargo.lock").write_text(
                '[[package]]\nname = "hew-example-compiler"\nversion = "0.10.0-rc2"\n'
            )
            subprocess.run(["git", "init", "-q", str(base)], check=True)
            subprocess.run(["git", "add", "nested/Cargo.lock"], cwd=base, check=True)
            command = [
                sys.executable,
                str(base / "scripts/version-locks.py"),
                "--check",
            ]
            result = subprocess.run(command, cwd=base, text=True, capture_output=True)
            self.assertNotEqual(result.returncode, 0)
            self.assertIn("nested/Cargo.lock", result.stderr)
            (base / "nested/Cargo.lock").write_text(
                '[[package]]\nname = "hew-example-compiler"\nversion = "0.11.0-rc1"\n'
            )
            result = subprocess.run(command, cwd=base, text=True, capture_output=True)
            self.assertEqual(result.returncode, 0, result.stderr)

            (base / "hew-sandbox-vm").mkdir()
            (base / "hew-sandbox-vm/package.json").write_text(
                '{"name": "@hew-lang/sandbox-vm", "version": "0.10.0"}\n'
            )
            (base / "hew-sandbox-vm/package-lock.json").write_text(
                '{"name": "@hew-lang/sandbox-vm", "version": "0.11.0-rc1", '
                '"packages": {"": {"version": "0.10.0"}}}\n'
            )
            subprocess.run(
                [
                    "git",
                    "add",
                    "hew-sandbox-vm/package.json",
                    "hew-sandbox-vm/package-lock.json",
                ],
                cwd=base,
                check=True,
            )
            result = subprocess.run(command, cwd=base, text=True, capture_output=True)
            self.assertNotEqual(result.returncode, 0)
            self.assertIn("hew-sandbox-vm/package.json", result.stderr)
            self.assertIn("hew-sandbox-vm/package-lock.json", result.stderr)
            (base / "hew-sandbox-vm/package.json").write_text(
                '{"name": "@hew-lang/sandbox-vm", "version": "0.11.0-rc1"}\n'
            )
            (base / "hew-sandbox-vm/package-lock.json").write_text(
                '{"name": "@hew-lang/sandbox-vm", "version": "0.11.0-rc1", '
                '"packages": {"": {"version": "0.11.0-rc1"}}}\n'
            )
            result = subprocess.run(command, cwd=base, text=True, capture_output=True)
            self.assertEqual(result.returncode, 0, result.stderr)

            (base / "hew-wasm-host").mkdir()
            (base / "hew-wasm-host/package.json").write_text(
                '{"name": "@hew-lang/wasm-host", "version": "0.10.0"}\n'
            )
            (base / "hew-wasm-host/package-lock.json").write_text(
                '{"name": "@hew-lang/wasm-host", "version": "0.11.0-rc1", '
                '"packages": {"": {"version": "0.10.0"}}}\n'
            )
            subprocess.run(
                [
                    "git",
                    "add",
                    "hew-wasm-host/package.json",
                    "hew-wasm-host/package-lock.json",
                ],
                cwd=base,
                check=True,
            )
            result = subprocess.run(command, cwd=base, text=True, capture_output=True)
            self.assertNotEqual(result.returncode, 0)
            self.assertIn("hew-wasm-host/package.json", result.stderr)
            self.assertIn("hew-wasm-host/package-lock.json", result.stderr)
            (base / "hew-wasm-host/package.json").write_text(
                '{"name": "@hew-lang/wasm-host", "version": "0.11.0-rc1"}\n'
            )
            (base / "hew-wasm-host/package-lock.json").write_text(
                '{"name": "@hew-lang/wasm-host", "version": "0.11.0-rc1", '
                '"packages": {"": {"version": "0.11.0-rc1"}}}\n'
            )
            result = subprocess.run(command, cwd=base, text=True, capture_output=True)
            self.assertEqual(result.returncode, 0, result.stderr)


if __name__ == "__main__":
    unittest.main()
