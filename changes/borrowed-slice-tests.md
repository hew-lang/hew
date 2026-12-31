### Changed

- Comparing part of a string no longer copies it: `s[a..].starts_with(p)`,
  `s[a..b] == p`, `p == s[a..b]` and `!=` read the text in place when `p` is a
  literal, a constant or a plain variable or field. A Markdown renderer runs
  54% fewer instructions. The comparison also no longer counts against
  `#[max_heap(N)]`.
