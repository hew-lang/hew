"""Exercise the nested error reference with repeated index filenames."""

from pathlib import Path
import runpy
import tempfile
import unittest


check = runpy.run_path(str(Path(__file__).parents[1] / "check-reference-links.py"))[
    "check"
]


class ReferenceLinks(unittest.TestCase):
    def test_nested_pages_resolve_from_the_linking_page(self):
        with tempfile.TemporaryDirectory() as directory:
            root = Path(directory)
            (root / "err").mkdir()
            (root / "index.html").write_text(
                '<a id="home" href="err/index.html#codes">'
            )
            (root / "err/index.html").write_text(
                '<a id="codes" href="../index.html#home"><a href="E.html">'
            )
            error = root / "err/E.html"
            error.write_text('<a href="index.html#codes"><a id="fix" href="#fix">')
            self.assertEqual(list(check(root)), [])
            error.write_text(
                '<a id="fix" href="index.html#home"><a id="fix" href="lost.html">'
            )
            self.assertEqual(
                list(check(root)),
                [
                    "Duplicate HTML id: err/E.html#fix",
                    "Missing anchor: err/E.html: index.html#home",
                    "Missing page: err/E.html: lost.html",
                ],
            )


if __name__ == "__main__":
    unittest.main()
