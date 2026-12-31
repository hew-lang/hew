### Security

- Markdown with many nested image wikilinks, `![[![[…]]]]`, no longer takes
  time that grows with the square of its length to render
  (`RUSTSEC-2026-0433`). Only the innermost one is now an image; the outer
  brackets stay as text. This covers `std.encoding.markdown` and `hew doc`.
