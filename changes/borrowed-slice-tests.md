### Changed

- Comparing part of a string no longer copies it: `s[a..].starts_with(p)`,
  `s[a..b] == p`, `p == s[a..b]` and `!=` read the text in place when `p` is a
  literal, a constant or a plain variable or field. A Markdown renderer runs
  54% fewer instructions. The comparison also no longer counts against
  `#[max_heap(N)]`.

### Fixed

- In the browser sandbox, `s[0..=-1]` on a string faults as it does in a
  compiled program, instead of giving an empty string.
