### Fixed

- `hew fmt` formats a list whose last item is an open range, as in `[1..,]`. It
  refused these files. `hew check` now explains `[1..]` as an open range that
  needs an end, where it said that an expression was missing.
