#!/usr/bin/env python3
"""Release notes keep working links when published as a GitHub release body."""

from __future__ import annotations

import importlib.util
import re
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
GH = f"https://github.com/{REPO}"
BLOB = f"{GH}/blob/v1.2.3"
ABSOLUTE = ("https://", "http://", "#", "mailto:")


class ReleaseNotesBody(unittest.TestCase):
    def render(self, text: str, ref: str = "v1.2.3", tag: str = "v1.2.3") -> str:
        return body.render(text, tag, ref, REPO)

    def test_repository_files_link_to_the_ref(self) -> None:
        self.assertEqual(
            self.render("See [BREAKING.md](../../BREAKING.md#hew-123).\n"),
            f"See [BREAKING.md]({BLOB}/BREAKING.md#hew-123).\n",
        )
        self.assertEqual(
            self.render("[guide](../hew-language-guide.md)"),
            f"[guide]({BLOB}/docs/hew-language-guide.md)",
        )
        self.assertEqual(
            self.render("[b](../../BREAKING.md)", ref="main"),
            f"[b]({GH}/blob/main/BREAKING.md)",
        )

    def test_a_leading_slash_is_the_repository_root(self) -> None:
        self.assertEqual(self.render("[c](/CHANGELOG.md)"), f"[c]({BLOB}/CHANGELOG.md)")

    def test_earlier_release_notes_link_to_their_release(self) -> None:
        self.assertEqual(
            self.render("[Hew 1.2.2](v1.2.2.md) and [rc](v1.2.3-rc1.md)"),
            f"[Hew 1.2.2]({GH}/releases/tag/v1.2.2)"
            f" and [rc]({GH}/releases/tag/v1.2.3-rc1)",
        )

    def test_later_or_anchored_release_notes_link_to_the_file(self) -> None:
        self.assertEqual(
            self.render("[next](v1.3.0.md) [x](v1.2.2.md#fixes)"),
            f"[next]({BLOB}/docs/releases/v1.3.0.md)"
            f" [x]({BLOB}/docs/releases/v1.2.2.md#fixes)",
        )

    def test_link_text_may_wrap(self) -> None:
        self.assertEqual(
            self.render("the [0.9 language and\ncohort](v0.9.0.md) notes"),
            f"the [0.9 language and\ncohort]({GH}/releases/tag/v0.9.0) notes",
        )

    def test_images_point_at_raw_files(self) -> None:
        self.assertEqual(
            self.render("![logo](../../assets/logo.png)"),
            f"![logo]({GH}/raw/v1.2.3/assets/logo.png)",
        )

    def test_titles_angle_brackets_and_references(self) -> None:
        self.assertEqual(
            self.render('[a](../a.md "Title") [b](<../b c.md>)\n\n[r]: ../r.md\n'),
            f'[a]({BLOB}/docs/a.md "Title") [b](<{BLOB}/docs/b c.md>)\n\n'
            f"[r]: {BLOB}/docs/r.md\n",
        )

    def test_absolute_anchor_and_outside_links_are_unchanged(self) -> None:
        text = (
            "[a](https://example.com/x) [b](#local) [c](mailto:x@example.com)"
            " [d](../../../elsewhere.md) [e](../../..)"
        )
        self.assertEqual(self.render(text), text)

    def test_code_is_unchanged(self) -> None:
        text = (
            "Use `[x](y.md)` here.\n"
            "~~~hew\n```\n[x](y.md)\n```\n~~~\n"
            "````\n```text\n[z](z.md)\n````\n"
            "[after](../a.md)\n"
        )
        rendered = self.render(text)
        self.assertIn("Use `[x](y.md)` here.", rendered)
        self.assertIn("```\n[x](y.md)\n```\n~~~\n", rendered)
        self.assertIn("```text\n[z](z.md)\n````\n", rendered)
        self.assertTrue(rendered.endswith(f"[after]({BLOB}/docs/a.md)\n"))

    def test_every_release_note_renders_without_relative_links(self) -> None:
        for notes in sorted((ROOT / "docs/releases").glob("v*.md")):
            with self.subTest(notes=notes.name):
                rendered = self.render(notes.read_text(), "main", notes.stem)
                prose = re.sub(r"(?ms)^ {0,3}(`{3,}|~{3,}).*?^ {0,3}\1", "", rendered)
                prose = body.CODE_SPAN.sub("", prose)
                for pattern in (body.INLINE, body.REFERENCE):
                    for match in pattern.finditer(prose):
                        target = match["dest"].strip("<>")
                        self.assertTrue(
                            target.startswith(ABSOLUTE), f"{notes.name}: {target}"
                        )


if __name__ == "__main__":
    unittest.main()
