#!/usr/bin/env python3
"""Exercise the Markdown link checker on small repositories."""

from __future__ import annotations

import importlib.util
from pathlib import Path
import subprocess
import tempfile
import textwrap
import unittest

ROOT = Path(__file__).resolve().parents[2]
SPEC = importlib.util.spec_from_file_location(
    "check_doc_links", ROOT / "scripts/check-doc-links.py"
)
assert SPEC and SPEC.loader
check_doc_links = importlib.util.module_from_spec(SPEC)
SPEC.loader.exec_module(check_doc_links)


class CheckDocLinksTest(unittest.TestCase):
    def repository(self, files: dict[str, str]) -> Path:
        directory = tempfile.TemporaryDirectory()
        self.addCleanup(directory.cleanup)
        root = Path(directory.name).resolve()
        for name, text in files.items():
            path = root / name
            path.parent.mkdir(parents=True, exist_ok=True)
            path.write_text(textwrap.dedent(text))
        subprocess.run(["git", "init", "-q", str(root)], check=True)
        subprocess.run(["git", "-C", str(root), "add", "."], check=True)
        return root

    def problems(self, files: dict[str, str]) -> list[str]:
        root = self.repository(files)
        return check_doc_links.check(root, check_doc_links.tracked_markdown(root))

    def test_unstaged_deletion_still_breaks_incoming_links(self) -> None:
        root = self.repository({"README.md": "[old](old.md)\n", "old.md": "# Old\n"})
        (root / "old.md").unlink()
        self.assertEqual(
            check_doc_links.check(root, check_doc_links.tracked_markdown(root)),
            ["README.md:1: old.md does not exist"],
        )

    def test_resolving_links_pass(self) -> None:
        self.assertEqual(
            self.problems(
                {
                    "README.md": """\
                        See [the guide](docs/guide.md#first-steps), [code](src/main.hew)
                        and [later](#a-later-section).

                        ## A later section
                        """,
                    "docs/guide.md": "# Guide\n\n## First steps\n",
                    "src/main.hew": "fn main() {}\n",
                }
            ),
            [],
        )

    def test_missing_file_and_heading_are_reported(self) -> None:
        problems = self.problems(
            {
                "README.md": "[gone](docs/gone.md) and [guide](docs/guide.md#missing)\n",
                "docs/guide.md": "# Guide\n",
            }
        )
        self.assertEqual(
            problems,
            [
                "README.md:1: docs/gone.md does not exist",
                "README.md:1: docs/guide.md#missing names no heading in docs/guide.md",
            ],
        )

    def test_link_wrapped_across_lines_reports_its_first_line(self) -> None:
        problems = self.problems(
            {
                "docs/a.md": "Intro.\n\nSee the [section in\n`b.md`](b.md#nowhere).\n",
                "docs/b.md": "# B\n",
            }
        )
        self.assertEqual(
            problems, ["docs/a.md:3: b.md#nowhere names no heading in docs/b.md"]
        )

    def test_paths_outside_the_repository_need_absolute_urls(self) -> None:
        problems = self.problems(
            {"docs/runbook.md": "[CI](../../actions/workflows/ci.yml)\n"}
        )
        self.assertEqual(
            problems,
            [
                "docs/runbook.md:1: ../../actions/workflows/ci.yml leaves the repository; use an absolute URL"
            ],
        )

    def test_code_absolute_and_external_links_are_ignored(self) -> None:
        self.assertEqual(
            self.problems(
                {
                    "README.md": """\
                        ```md
                        [inside a fence](missing.md)
                        ```

                        `[inside a span](missing.md)` [site](/docs/x) [web](https://hew.sh/x)
                        """,
                }
            ),
            [],
        )

    def test_github_slugs_and_duplicate_headings(self) -> None:
        self.assertEqual(
            self.problems(
                {
                    "README.md": "[a](g.md#hew-0120) [b](g.md#notes-1) [c](g.md#hew-watch-mode) [d](g.md#custom)\n",
                    "g.md": '# Hew 0.12.0\n## Notes\n## Notes\n## `hew watch` mode\n<a id="custom"></a>\n',
                }
            ),
            [],
        )


if __name__ == "__main__":
    unittest.main()
