#!/usr/bin/env python3
"""Release notes keep working links when published as a GitHub release body."""

from __future__ import annotations

import importlib.util
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
SPEC = importlib.util.spec_from_file_location(
    "release_notes_body", ROOT / "scripts/release-notes-body.py"
)
assert SPEC and SPEC.loader
body = importlib.util.module_from_spec(SPEC)
SPEC.loader.exec_module(body)

REPO = "hew-lang/hew"
BLOB = f"https://github.com/{REPO}/blob/v1.2.3"


class ReleaseNotesBody(unittest.TestCase):
    def render(self, text: str, ref: str = "v1.2.3") -> str:
        return body.render(text, ref, REPO)

    def test_repository_files_link_to_the_tag(self) -> None:
        self.assertEqual(
            self.render("See [BREAKING.md](../../BREAKING.md#hew-123).\n"),
            f"See [BREAKING.md]({BLOB}/BREAKING.md#hew-123).\n",
        )
        self.assertEqual(
            self.render("[guide](../hew-language-guide.md)"),
            f"[guide]({BLOB}/docs/hew-language-guide.md)",
        )

    def test_other_release_notes_link_to_their_release(self) -> None:
        self.assertEqual(
            self.render("[Hew 1.2.2](v1.2.2.md) and [rc](v1.3.0-rc1.md)"),
            f"[Hew 1.2.2](https://github.com/{REPO}/releases/tag/v1.2.2)"
            f" and [rc](https://github.com/{REPO}/releases/tag/v1.3.0-rc1)",
        )

    def test_a_ref_overrides_the_tag(self) -> None:
        self.assertEqual(
            self.render("[b](../../BREAKING.md)", ref="main"),
            f"[b](https://github.com/{REPO}/blob/main/BREAKING.md)",
        )

    def test_absolute_anchor_and_code_links_are_unchanged(self) -> None:
        text = (
            "[a](https://example.com/x) [b](#local) [c](mailto:x@example.com)\n"
            '```hew\nlet s = "[x](y.md)";\n```\n'
        )
        rendered = self.render(text)
        self.assertIn("[a](https://example.com/x) [b](#local) [c](mailto:", rendered)
        self.assertIn('let s = "[x](y.md)";', rendered)

    def test_every_release_note_renders_without_relative_links(self) -> None:
        for notes in sorted((ROOT / "docs/releases").glob("v*.md")):
            with self.subTest(notes=notes.name):
                fenced = False
                for line in self.render(notes.read_text(), notes.stem).splitlines():
                    if body.FENCE.match(line):
                        fenced = not fenced
                        continue
                    if fenced:
                        continue
                    for match in body.LINK.finditer(line):
                        target = match.group(2)
                        self.assertTrue(
                            target.startswith(("https://", "http://", "#", "mailto:")),
                            f"{notes.name}: {target}",
                        )


if __name__ == "__main__":
    unittest.main()
