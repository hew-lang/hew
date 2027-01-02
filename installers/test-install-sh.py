#!/usr/bin/env python3
"""Exercise the Unix installer's handling of real and incomplete archives."""

import hashlib
import io
import os
from pathlib import Path
import platform
import subprocess
import tarfile
import tempfile
import unittest


INSTALLER = Path(__file__).with_name("install.sh")


@unittest.skipUnless(
    platform.system() == "Linux" and platform.machine() == "x86_64",
    "Linux x86-64 fixture",
)
class InstallerTest(unittest.TestCase):
    def setUp(self):
        self.temp = tempfile.TemporaryDirectory(prefix="hew-installer-test-")
        self.addCleanup(self.temp.cleanup)
        self.root = Path(self.temp.name)
        self.prefix = self.root / "install"
        self.fixture = self.root / "release"
        self.fixture.mkdir()
        bin_dir = self.root / "mock-bin"
        bin_dir.mkdir()
        curl = bin_dir / "curl"
        curl.write_text("""#!/bin/sh
while [ "$#" -gt 0 ]; do
    case "$1" in
        -o) destination=$2; shift 2 ;;
        -*) shift ;;
        *) url=$1; shift ;;
    esac
done
if [ -z "${destination:-}" ]; then
    cat "$HEW_FIXTURE/releases.json"
    exit
fi
cp "$HEW_FIXTURE/${url##*/}" "$destination"
""")
        curl.chmod(0o755)
        self.env = dict(
            os.environ,
            PATH=f"{bin_dir}:{os.environ['PATH']}",
            HEW_FIXTURE=str(self.fixture),
            TMPDIR=str(self.root),
        )

    def archive(self, compiler=True, optional=False, shared_runtime=None, std=()):
        name = "hew-v0.10.0-linux-x86_64.tar.gz"
        archive = self.fixture / name
        files = {"lib/libhew.a": b"test library"}
        files.update((f"std/{module}", b"// new\n") for module in std)
        if shared_runtime is not None:
            files["lib/libhew.so.0.10.0"] = shared_runtime
        if compiler:
            files["bin/hew"] = b"#!/bin/sh\nexit 0\n"
        if optional:
            files["bin/hew-live-host"] = b"#!/bin/sh\nexit 0\n"
            files["bin/hew-live-node"] = b"#!/bin/sh\nexit 0\n"
        with tarfile.open(archive, "w:gz") as tar:
            for path, content in files.items():
                entry = tarfile.TarInfo(f"hew-v0.10.0-linux-x86_64/{path}")
                entry.size = len(content)
                entry.mode = 0o755 if path.startswith("bin/") else 0o644
                tar.addfile(entry, io.BytesIO(content))
        digest = hashlib.sha256(archive.read_bytes()).hexdigest()
        (self.fixture / "hew-v0.10.0-checksums.txt").write_text(f"{digest}  {name}\n")

    def run_installer(self, *args, version=("--version", "0.10.0")):
        return subprocess.run(
            ["sh", str(INSTALLER), *version, "--prefix", str(self.prefix), *args],
            env=self.env,
            text=True,
            capture_output=True,
            check=False,
        )

    def test_missing_compiler_is_repaired_and_companion_executables_are_installed(self):
        self.archive(optional=True)
        self.prefix.mkdir()
        (self.prefix / ".hew-version").write_text("0.10.0")
        result = self.run_installer()
        self.assertEqual(result.returncode, 0, result.stdout + result.stderr)
        self.assertIn("restoring the release toolchain", result.stdout)
        self.assertTrue(os.access(self.prefix / "bin/hew", os.X_OK))
        self.assertTrue(os.access(self.prefix / "bin/hew-live-host", os.X_OK))
        self.assertTrue(os.access(self.prefix / "bin/hew-live-node", os.X_OK))

    def test_upgrade_replaces_the_standard_library(self):
        self.archive(std=["fs.hew"])
        std = self.prefix / "std"
        std.mkdir(parents=True)
        (std / "fs.hew").write_text("// old\n")
        (std / "removed.hew").write_text("// old\n")
        (self.prefix / ".hew-version").write_text("0.9.0")
        result = self.run_installer()
        self.assertEqual(result.returncode, 0, result.stdout + result.stderr)
        self.assertEqual([path.name for path in std.iterdir()], ["fs.hew"])
        self.assertEqual((std / "fs.hew").read_text(), "// new\n")

    def test_files_hew_did_not_install_are_kept(self):
        self.archive(std=["fs.hew"])
        std = self.prefix / "std"
        std.mkdir(parents=True)
        (std / "mine.txt").write_text("mine")
        result = self.run_installer()
        self.assertEqual(result.returncode, 0, result.stdout + result.stderr)
        self.assertEqual((std / "mine.txt").read_text(), "mine")

    def test_healthy_same_version_does_not_download(self):
        (self.prefix / "bin").mkdir(parents=True)
        binary = self.prefix / "bin/hew"
        binary.write_text("existing")
        binary.chmod(0o755)
        (self.prefix / ".hew-version").write_text("0.10.0")
        result = self.run_installer()
        self.assertEqual(result.returncode, 0, result.stdout + result.stderr)
        self.assertIn("already installed", result.stdout)
        self.assertEqual(binary.read_text(), "existing")

    def test_archive_without_compiler_fails_without_recording_success(self):
        self.archive(compiler=False)
        result = self.run_installer()
        self.assertNotEqual(result.returncode, 0)
        self.assertIn("missing required binary: hew", result.stderr)
        self.assertFalse((self.prefix / ".hew-version").exists())

    def test_an_archive_with_another_checksum_is_not_installed(self):
        self.archive()
        sums = self.fixture / "hew-v0.10.0-checksums.txt"
        digest, name = sums.read_text().split()
        sums.write_text(f"{'0' * 64}  {name}\n")
        result = self.run_installer()
        self.assertEqual(result.returncode, 1, result.stdout + result.stderr)
        self.assertIn(
            f"checksum mismatch\n  expected: {'0' * 64}\n  got:      {digest}\n",
            result.stderr,
        )
        self.assertFalse(self.prefix.exists())

    def test_shared_runtimes_install_side_by_side_and_replace_by_rename(self):
        self.archive(shared_runtime=b"runtime 0.10.0, new build")
        lib = self.prefix / "lib"
        lib.mkdir(parents=True)
        older = lib / "libhew.so.0.9.0"
        older.write_bytes(b"runtime 0.9.0")
        current = lib / "libhew.so.0.10.0"
        current.write_bytes(b"runtime 0.10.0, old build")
        # A running program's mapping behaves like this second link: the
        # installer must not rewrite the file it names.
        mapped = self.root / "mapped-runtime"
        os.link(current, mapped)
        result = self.run_installer()
        self.assertEqual(result.returncode, 0, result.stdout + result.stderr)
        self.assertEqual(current.read_bytes(), b"runtime 0.10.0, new build")
        self.assertEqual(mapped.read_bytes(), b"runtime 0.10.0, old build")
        self.assertEqual(older.read_bytes(), b"runtime 0.9.0")
        self.assertTrue(os.access(current, os.X_OK))
        self.assertEqual([path.name for path in lib.glob(".*.new")], [])

    def test_freebsd_requires_a_supported_userland_and_archive(self):
        commands = self.root / "mock-bin"
        for name, body in {
            "uname": 'case "$1" in -s) echo FreeBSD ;; -m) echo "$TEST_ARCH" ;; -r) echo 16.0-RELEASE ;; esac',
            "freebsd-version": 'test "$1" = -u && echo "$TEST_USERLAND"',
        }.items():
            path = commands / name
            path.write_text(f"#!/bin/sh\n{body}\n")
            path.chmod(0o755)

        self.env.update(TEST_ARCH="amd64", TEST_USERLAND="15.0-RELEASE-p9")
        (self.prefix / "bin").mkdir(parents=True)
        binary = self.prefix / "bin/hew"
        binary.write_text("working compiler")
        marker = self.prefix / ".hew-version"
        marker.write_text("0.9.0")
        result = self.run_installer()
        self.assertNotEqual(result.returncode, 0)
        self.assertIn("FreeBSD 15.1 or newer", result.stderr)
        self.assertNotIn("Downloading", result.stdout)
        self.assertEqual(marker.read_text(), "0.9.0")
        self.assertEqual(binary.read_text(), "working compiler")

        for version in ("15.1-RELEASE", "15.10-STABLE", "16.0-CURRENT"):
            with self.subTest(userland=version):
                self.env["TEST_USERLAND"] = version
                result = self.run_installer("--dry-run")
                self.assertEqual(result.returncode, 0, result.stderr)
                self.assertIn("freebsd-x86_64.tar.gz", result.stdout)

        self.env["TEST_ARCH"] = "arm64"
        result = self.run_installer("--dry-run")
        self.assertNotEqual(result.returncode, 0)
        self.assertIn("amd64", result.stderr)

    def publish(self, *tags):
        listing = "".join(f'    "tag_name": "{tag}",\n' for tag in tags)
        (self.fixture / "releases.json").write_text(listing)

    def install_version(self, version):
        (self.prefix / "bin").mkdir(parents=True, exist_ok=True)
        binary = self.prefix / "bin/hew"
        binary.write_text("existing")
        binary.chmod(0o755)
        (self.prefix / ".hew-version").write_text(version)

    def test_candidates_are_installed_only_when_asked_for(self):
        self.publish("v0.11.0-rc1", "observe-desktop-v0.2.0", "v0.10.0", "v0.9.0")
        for args, tag in (
            ([], "v0.10.0"),
            (["--stable"], "v0.10.0"),
            (["--next"], "v0.11.0-rc1"),
            (["--version", "0.11.0-rc1"], "v0.11.0-rc1"),
        ):
            with self.subTest(args=args):
                result = self.run_installer("--dry-run", version=args)
                self.assertEqual(result.returncode, 0, result.stderr)
                self.assertRegex(result.stdout, rf"tag: +{tag}\n")
        result = self.run_installer("--next", "--stable", version=())
        self.assertNotEqual(result.returncode, 0)

    def test_an_installed_candidate_is_kept_until_a_version_is_named(self):
        self.archive()
        self.publish("v0.11.0-rc1", "v0.10.0")
        self.install_version("0.11.0-rc1")
        result = self.run_installer(version=())
        self.assertEqual(result.returncode, 0, result.stderr)
        self.assertIn("v0.11.0-rc1", result.stdout)
        self.assertIn("newer than v0.10.0, so it stays", result.stdout)
        self.assertIn("--version 0.10.0", result.stdout)
        self.assertEqual((self.prefix / "bin/hew").read_text(), "existing")

        result = self.run_installer()
        self.assertEqual(result.returncode, 0, result.stderr)
        self.assertEqual((self.prefix / ".hew-version").read_text().strip(), "0.10.0")

    def test_a_candidate_is_replaced_by_its_finished_release(self):
        self.archive()
        self.publish("v0.10.0", "v0.10.0-rc2")
        self.install_version("0.10.0-rc2")
        result = self.run_installer(version=())
        self.assertEqual(result.returncode, 0, result.stderr)
        self.assertEqual((self.prefix / ".hew-version").read_text().strip(), "0.10.0")

    def test_dry_run_does_not_create_installation(self):
        result = self.run_installer("--dry-run")
        self.assertEqual(result.returncode, 0, result.stdout + result.stderr)
        self.assertIn("v0.10.0", result.stdout)
        self.assertFalse(self.prefix.exists())


if __name__ == "__main__":
    unittest.main()
