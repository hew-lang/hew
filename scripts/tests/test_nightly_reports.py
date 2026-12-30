"""A scheduled workflow reports its failures only if ci-upkeep.yml names it."""

import re
import unittest
from pathlib import Path

WORKFLOWS = Path(__file__).resolve().parents[2] / ".github/workflows"


class NightlyReports(unittest.TestCase):
    def test_every_scheduled_workflow_reports_its_failures(self):
        scheduled = set()
        for path in WORKFLOWS.glob("*.yml"):
            text = path.read_text(encoding="utf-8")
            if re.search(r"^  schedule:$", text, re.MULTILINE):
                scheduled.add(re.search(r"^name: (.+)$", text, re.MULTILINE)[1])
        self.assertTrue(scheduled)

        upkeep = (WORKFLOWS / "ci-upkeep.yml").read_text(encoding="utf-8")
        names = re.search(r"^    workflows:\n((?:      - .+\n)+)", upkeep, re.MULTILINE)
        reported = {line.strip()[2:] for line in names[1].splitlines()}
        self.assertEqual(reported, scheduled | {"CI"})


if __name__ == "__main__":
    unittest.main()
