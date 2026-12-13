#!/usr/bin/env python3
"""Check packaged SDK loop and debug qualification."""

import importlib.util
import io
import json
import os
from pathlib import Path
import subprocess
import tarfile
import tempfile
import unittest
import zipfile


ROOT = Path(__file__).resolve().parents[2]
spec = importlib.util.spec_from_file_location(
    "packaged_sdk", ROOT / "scripts/test-packaged-sdk.py"
)
packaged_sdk = importlib.util.module_from_spec(spec)
spec.loader.exec_module(packaged_sdk)


class LiveCompilerIdentity(unittest.TestCase):
    def test_transport_matches_the_relocated_compiler_build(self):
        for version in ("hew 0.13.1-dev.1+abc1234", "hew 0.13.1"):
            identity = f"{version}\nbuild-id 1234abcd"
            manifest = {"compiler": identity, "target": "x86_64-linux"}
            verbose = (identity + "\n").encode()
            packaged_sdk.check_live_compiler(manifest, version, verbose)
            for other in (version, f"{version}\nbuild-id 1234abce"):
                with (
                    self.subTest(other=other),
                    self.assertRaisesRegex(RuntimeError, "compiler identity differs"),
                ):
                    packaged_sdk.check_live_compiler(
                        dict(manifest, compiler=other), version, verbose
                    )
            with self.assertRaisesRegex(RuntimeError, "target differs"):
                packaged_sdk.check_live_compiler(
                    dict(manifest, target="aarch64-linux"), version, verbose
                )
            with self.assertRaisesRegex(RuntimeError, "GNU build ID"):
                packaged_sdk.check_live_compiler(
                    dict(manifest, compiler=version), version, version.encode()
                )


class RegisterRecurrence(unittest.TestCase):
    loops = """Loop info for function 'run':
Loop at depth 1 containing: %head<header>,%slow<exiting>,%join<latch><exiting>
"""
    ir = """@hew_poll = external thread_local local_unnamed_addr global { i32, i32, ptr }
@other_poll = external thread_local global i32
declare ptr @llvm.threadlocal.address.p0(ptr)
declare i32 @hew_stackful_poll(i32)
declare void @other()
define i64 @run(ptr %scratch, i1 %again) {
entry:
  %slot = tail call align 8 ptr @llvm.threadlocal.address.p0(ptr @hew_poll)
  %start = load i32, ptr %slot, align 8
  br label %head
head:
  %budget = phi i32 [ %carry, %join ], [ %start, %entry ]
  %value = phi i64 [ %result, %join ], [ 3, %entry ]
  %next = add i32 %budget, -1
  store i32 %next, ptr %slot, align 8
  %empty = icmp slt i32 %next, 1
  br i1 %empty, label %slow, label %join, !prof !0
slow:
  %status = call i32 @hew_stackful_poll(i32 4000)
  store i32 4000, ptr %slot, align 8
  %ok = icmp eq i32 %status, 0
  br i1 %ok, label %join, label %cancel
join:
  %carry = phi i32 [ %next, %head ], [ 4000, %slow ]
  %product = mul i64 %value, 1664525
  %result = urem i64 %product, 2147483647
  br i1 %again, label %head, label %exit
cancel:
  ret i64 -1
exit:
  ret i64 %result
}
!0 = !{!"branch_weights", i32 1, i32 3999}
"""

    def test_countdown_and_refill_are_scheduler_state(self):
        self.assertEqual(
            packaged_sdk.require_register_recurrence(self.ir, self.loops),
            [("run", ["head", "slow", "join"])],
        )

    def test_budget_and_branch_weights_can_change(self):
        changed = self.ir.replace("4000", "200").replace(", !prof !0", "")
        packaged_sdk.require_register_recurrence(changed, self.loops)

    def test_spills_calls_and_poll_lookalikes_fail(self):
        for old, new in (
            ("%next = add", "store i64 %value, ptr %scratch\n  %next = add"),
            ("%product = mul", "%spill = load i64, ptr %scratch\n  %product = mul"),
            ("%ok = icmp", "call void @other()\n  %ok = icmp"),
            ("%product = mul", "call void @other()\n  %product = mul"),
            ("@hew_stackful_poll(", "@hew_stackful_poll_disguised("),
            ("ptr @hew_poll)", "ptr @other_poll)"),
            ("store i32 %next, ptr %slot", "store i32 %next, ptr %scratch"),
            ("store i32 4000, ptr %slot", "store i32 4000, ptr %scratch"),
            ("store i32 %next", "store i32 %start"),
            ("i32 4000)", "i32 1)"),
            ("label %slow, label %join", "label %join, label %slow"),
        ):
            with (
                self.subTest(change=new),
                self.assertRaisesRegex(RuntimeError, "keep loop state in registers"),
            ):
                packaged_sdk.require_register_recurrence(
                    self.ir.replace(old, new), self.loops
                )


class WindowsDebugAcceptance(unittest.TestCase):
    def setUp(self):
        self.temp = tempfile.TemporaryDirectory()
        self.addCleanup(self.temp.cleanup)
        self.output = Path(self.temp.name)
        self.sdk = self.output / "sdk"
        (self.sdk / "bin").mkdir(parents=True)
        (self.sdk / "bin/hew.exe").write_bytes(b"compiler")
        self.archive = self.output / "debug.zip"
        with zipfile.ZipFile(self.archive, "w") as package:
            package.writestr("hew-debug/hew.pdb", b"matching compiler symbols")
        self.labels = []
        self.reject_wrong_pdb = True
        self.resolve_pdb = True

    def run_command(self, label, command, **kwargs):
        self.labels.append(label)
        if label == "debug-build":
            (self.output / "p.pdb").write_bytes(b"different program symbols")
        elif label == "debug-wrong-pdb":
            if self.reject_wrong_pdb:
                return 1, b"", b"different build"
            return 0, b"", b""
        elif label == "debug-failure":
            record = {
                "message": "too big",
                "frames": [{"hew_fn": "level2", "pc": "0x1001"}],
                "build": {"image_base": "0x1000"},
            }
            (self.output / "failure.ndjson").write_text(json.dumps(record) + "\n")
            return 1, b"", b""
        elif label.startswith("debug-symbolize-"):
            return 0, b"level2 at p.hew:3" if self.resolve_pdb else b"??", b""
        return 0, b"", b""

    def qualify(self):
        return packaged_sdk.check_windows_debug_sdk(
            self.sdk,
            self.archive,
            self.output,
            ROOT / "tests/packaged-sdk/debug-failure.hew",
            self.run_command,
        )

    def test_qualifies_both_image_and_generated_pdb(self):
        self.qualify()
        self.assertEqual(
            (self.sdk / "bin/hew.pdb").read_bytes(), b"matching compiler symbols"
        )
        self.assertIn("debug-symbolize-image", self.labels)
        self.assertIn("debug-symbolize-pdb", self.labels)

    def test_rejects_missing_compiler_pdb(self):
        with zipfile.ZipFile(self.archive, "w") as package:
            package.writestr("hew-debug/other.pdb", b"symbols")
        with self.assertRaisesRegex(RuntimeError, "one compiler PDB"):
            self.qualify()

    def test_rejects_a_symbolizer_that_accepts_the_wrong_pdb(self):
        self.reject_wrong_pdb = False
        with self.assertRaisesRegex(RuntimeError, "mismatched compiler PDB"):
            self.qualify()

    def test_rejects_unresolved_failure(self):
        self.resolve_pdb = False
        with self.assertRaisesRegex(RuntimeError, "did not resolve"):
            self.qualify()


class MacosSplitSymbols(unittest.TestCase):
    @unittest.skipIf(os.name == "nt", "requires POSIX symlink and shell semantics")
    def test_copies_cargo_symlink_target_into_the_archive(self):
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            built = root / "built"
            dwarf = built / "deps/hew-hash.dSYM/Contents/Resources/DWARF/hew-hash"
            dwarf.parent.mkdir(parents=True)
            dwarf.write_bytes(b"compiler dwarf")
            (built / "hew.dSYM").symlink_to("deps/hew-hash.dSYM")
            binary = root / "hew"
            binary.write_bytes(b"compiler")
            tools = root / "tools"
            tools.mkdir()
            strip = tools / "strip"
            strip.write_text("#!/bin/sh\nexit 0\n")
            strip.chmod(0o755)
            destination = root / "debug"
            subprocess.run(
                [
                    "sh",
                    ROOT / "scripts/split-debug-symbols.sh",
                    "--triple",
                    "aarch64-apple-darwin",
                    "--built-dir",
                    built,
                    "--binary",
                    binary,
                    "--destination",
                    destination,
                ],
                env={
                    **os.environ,
                    "PATH": str(tools) + os.pathsep + os.environ["PATH"],
                },
                check=True,
            )
            bundle = destination / "hew.dSYM"
            self.assertFalse(bundle.is_symlink())
            self.assertEqual(
                (bundle / "Contents/Resources/DWARF/hew-hash").read_bytes(),
                b"compiler dwarf",
            )


class MacosDebugAcceptance(unittest.TestCase):
    def setUp(self):
        self.temp = tempfile.TemporaryDirectory()
        self.addCleanup(self.temp.cleanup)
        self.output = Path(self.temp.name)
        self.sdk = self.output / "sdk"
        (self.sdk / "bin").mkdir(parents=True)
        (self.sdk / "bin/hew").write_bytes(b"compiler")
        self.archive = self.output / "debug.tar.gz"
        self.match_uuid = True
        self.line_table = True
        self.make_archive()

    def make_archive(self, dangling=False):
        with tarfile.open(self.archive, "w:gz") as package:
            if dangling:
                item = tarfile.TarInfo("hew-debug/hew.dSYM")
                item.type = tarfile.SYMTYPE
                item.linkname = "deps/hew.dSYM"
                package.addfile(item)
            else:
                data = b"compiler dwarf"
                item = tarfile.TarInfo(
                    "hew-debug/hew.dSYM/Contents/Resources/DWARF/hew-hash"
                )
                item.size = len(data)
                package.addfile(item, io.BytesIO(data))
                plist = b"plist"
                item = tarfile.TarInfo("hew-debug/hew.dSYM/Contents/Info.plist")
                item.size = len(plist)
                package.addfile(item, io.BytesIO(plist))

    def run_command(self, label, command, **kwargs):
        if label == "debug-dsym-lines":
            return 0, b"file_names[  1]:" if self.line_table else b"", b""
        uuid = "AAAAAAAA-AAAA-AAAA-AAAA-AAAAAAAAAAAA"
        if label == "debug-dsym-uuid" and not self.match_uuid:
            uuid = "BBBBBBBB-BBBB-BBBB-BBBB-BBBBBBBBBBBB"
        return 0, f"UUID: {uuid} (arm64) image\n".encode(), b""

    def qualify(self):
        return packaged_sdk.check_macos_debug_sdk(
            self.sdk, self.archive, self.output, self.run_command
        )

    def test_qualifies_matching_dwarf_and_line_table(self):
        self.qualify()
        self.assertEqual(
            (self.output / "packaged-hew.dwarf").read_bytes(), b"compiler dwarf"
        )

    def test_rejects_dangling_cargo_bundle(self):
        self.make_archive(dangling=True)
        with self.assertRaisesRegex(RuntimeError, "one compiler DWARF"):
            self.qualify()

    def test_rejects_wrong_uuid_and_missing_line_table(self):
        self.match_uuid = False
        with self.assertRaisesRegex(RuntimeError, "UUIDs differ"):
            self.qualify()
        self.match_uuid = True
        self.line_table = False
        with self.assertRaisesRegex(RuntimeError, "no source line table"):
            self.qualify()


if __name__ == "__main__":
    unittest.main()
