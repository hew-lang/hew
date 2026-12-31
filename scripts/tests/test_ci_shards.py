#!/usr/bin/env python3
"""Exercise weighted CI selection against live inventories and recorded jobs."""

import json
import shutil
import subprocess
import sys
import tempfile
import unittest
import zipfile
from pathlib import Path


class Shards(unittest.TestCase):
    def setUp(self):
        scratch = tempfile.TemporaryDirectory()
        self.addCleanup(scratch.cleanup)
        self.root = Path(scratch.name)
        self.script = self.root / "ci-shards.py"
        shutil.copyfile(
            Path(__file__).resolve().parents[1] / self.script.name, self.script
        )
        self.weights = self.script.with_suffix(".json")

    def invoke(self, *args):
        return subprocess.check_output(
            [sys.executable, self.script, *args], text=True, stderr=subprocess.PIPE
        ).strip()

    def test_resize_preserves_inventory(self):
        # The recorded legs can outnumber the new ones or vice versa.
        self.weights.write_text(
            json.dumps(
                {
                    "acceptance total": 100,
                    "kind run": 2,
                    "acceptance 2": 1,
                    "nextest 3": 1,
                    "known": 80,
                }
            )
        )
        cases = ["known"] + [f"new{i}" for i in range(15)]
        rows = self.root / "rows"
        rows.write_text(
            "".join(
                f"ROW {case} profile=O{level}\n" for case in cases for level in (0, 2)
            )
        )
        inventory = self.root / "inventory"
        matched = {"ignored": False, "filter-match": {"status": "matches"}}
        suites = {name: {"testcases": {"test": matched}} for name in cases}
        suites["ignored"] = {"testcases": {"test": dict(matched, ignored=True)}}
        inventory.write_text(json.dumps({"rust-suites": suites}))
        for count in (2, 5):
            size = ("--shards", str(count))
            acceptance = [
                self.invoke("acceptance", str(i), rows, *size) for i in range(count)
            ]
            self.assertCountEqual(" ".join(acceptance).split()[1::2], cases)
            filters = [
                self.invoke("nextest", str(i + 1), inventory, *size)
                for i in range(count)
            ]
            self.assertCountEqual(
                " | ".join(filters).split(" | "),
                [f"binary_id(={name})" for name in cases],
            )
            for group, index, source in (
                ("nextest", 0, inventory),
                ("acceptance", count, rows),
            ):
                with self.assertRaises(subprocess.CalledProcessError) as failure:
                    self.invoke(group, str(index), source, *size)
                self.assertIn(f"invalid {group} shard", failure.exception.stderr)

    def test_a_runner_with_other_gates_still_gets_a_case(self):
        self.weights.write_text(
            json.dumps({"acceptance total": 100, "acceptance 0": 500, "kind run": 2})
        )
        rows = self.root / "rows"
        rows.write_text("".join(f"ROW c{i} profile=O0\n" for i in range(9)))
        for index in range(3):
            self.assertTrue(
                self.invoke("acceptance", str(index), rows, "--shards", "3")
            )

    def test_the_runner_count_follows_the_measured_work(self):
        self.weights.write_text(json.dumps({"slow": 4000, "slower": 12000}))
        matched = {"ignored": False, "filter-match": {"status": "matches"}}
        skipped = dict(matched, **{"filter-match": {"status": "mismatch"}})
        inventory = self.root / "inventory"
        many = ["slow", "slower", *"abcdefghij"]
        for selected, expected in (
            ([], []),
            (["new"], [1]),
            (["slow", "slower"], [1, 2]),
            (many, list(range(1, 9))),
        ):
            suites = {
                name: {"testcases": {"test": matched if name in selected else skipped}}
                for name in ["new", *many]
            }
            inventory.write_text(json.dumps({"rust-suites": suites}))
            self.assertEqual(
                json.loads(self.invoke("nextest-shards", inventory)), expected
            )

    def test_files_of_the_cli_suite_stay_whole(self):
        self.weights.write_text(json.dumps({"hew-cli::suite a::": 900}))
        matched = {"ignored": False, "filter-match": {"status": "matches"}}
        tests = {name: matched for name in ("a::x", "a::nested::y", "ab::x")}
        inventory = self.root / "inventory"
        inventory.write_text(
            json.dumps({"rust-suites": {"hew-cli::suite": {"testcases": tests}}})
        )
        filters = [
            self.invoke("nextest", str(shard), inventory, "--shards", "2")
            for shard in (1, 2)
        ]
        self.assertCountEqual(
            filters,
            [
                "(binary_id(=hew-cli::suite) & (test(/^a::/)))",
                "(binary_id(=hew-cli::suite) & (test(/^ab::/)))",
            ],
        )

    def test_part_of_a_binary_costs_that_part(self):
        self.weights.write_text(json.dumps({"slow": 12000}))
        matched = {"ignored": False, "filter-match": {"status": "matches"}}
        skipped = dict(matched, **{"filter-match": {"status": "mismatch"}})
        inventory = self.root / "inventory"
        tests = {f"t{i}": matched if i == 0 else skipped for i in range(10)}
        suites = {name: {"testcases": {"t": matched}} for name in "abcd"}
        suites["slow"] = {"testcases": tests}
        inventory.write_text(json.dumps({"rust-suites": suites}))
        self.assertEqual(json.loads(self.invoke("nextest-shards", inventory)), [1, 2])

    def test_refresh_prices_whole_cases_and_binaries(self):
        jobs = self.root / "run.json"
        step = {
            "name": "Run core acceptance partition",
            "conclusion": "success",
            "startedAt": "2026-01-01T00:00:01Z",
            "completedAt": "2026-01-01T00:00:11Z",
        }
        jobs.write_text(
            json.dumps(
                {
                    "jobs": [
                        {
                            "name": f"Core acceptance and integrations ({i}/2)",
                            "steps": [step],
                        }
                        for i in range(2)
                    ]
                }
            )
        )
        with zipfile.ZipFile(jobs.with_suffix(".zip"), "w") as logs:
            logs.writestr(
                "1_Core acceptance (0_2).txt", "TIME a run 2.0s\nTIME b run 3.0s\n"
            )
            logs.writestr("2_Core acceptance (1_2).txt", "TIME costly run 84.36s\n")
            logs.writestr(
                "3_Workspace nextest (1_2).txt",
                "PASS [ 1.0s] (1/2) suite a\nPASS [ 2.5s] (2/2) suite b\n"
                "tests run:\nPASS [ 5.0s] (1/1) extra c\n",
            )
        self.invoke("refresh", jobs)
        self.assertEqual(
            json.loads(self.weights.read_text()),
            {
                "acceptance total": 20,
                "kind run": 3,
                "case costly": 84.36,
                "suite": 3.5,
            },
        )


if __name__ == "__main__":
    unittest.main()
