#!/usr/bin/env python3
"""Check local HTML links and anchors in a generated Hew reference."""

from html.parser import HTMLParser
from pathlib import Path
import posixpath
import sys
from urllib.parse import unquote, urlsplit


class Page(HTMLParser):
    def __init__(self):
        super().__init__()
        self.ids = set()
        self.duplicates = set()
        self.links = []

    def handle_starttag(self, tag, attrs):
        attrs = dict(attrs)
        anchor = attrs.get("id")
        if anchor is not None:
            if anchor in self.ids:
                self.duplicates.add(anchor)
            self.ids.add(anchor)
        if attrs.get("href"):
            self.links.append(attrs["href"])


def check(root):
    pages = {}
    for path in root.rglob("*.html"):
        page = Page()
        page.feed(path.read_text(encoding="utf-8"))
        page.close()
        pages[path.relative_to(root).as_posix()] = page

    if "index.html" not in pages:
        yield "Missing reference index.html"
    for source, page in sorted(pages.items()):
        for anchor in sorted(page.duplicates):
            yield f"Duplicate HTML id: {source}#{anchor}"
        for href in page.links:
            url = urlsplit(href)
            if url.scheme or url.netloc or url.path.startswith("/"):
                continue
            target = source
            if url.path:
                target = posixpath.normpath(
                    posixpath.join(posixpath.dirname(source), unquote(url.path))
                )
            if not target.endswith(".html"):
                continue
            if target not in pages:
                yield f"Missing page: {source}: {href}"
            elif url.fragment and unquote(url.fragment) not in pages[target].ids:
                yield f"Missing anchor: {source}: {href}"


if __name__ == "__main__":
    errors = list(check(Path(sys.argv[1])))
    if errors:
        raise SystemExit("\n".join(errors))
