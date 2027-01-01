### Fixed

- `hew fmt` keeps a list on several lines when an item has type arguments, as
  in `make<A, B>(x)`. It joined the list onto one line.
- `hew fmt` formats a record whose `..base` has a comment beside it or fields
  after it, and `82 .e7`, a field named like an exponent. It refused these files.
- `hew fmt` formats a list whose last item is an open range, as in `[1..,]`. It
  refused these files. `hew check` now explains `[1..]` as an open range that
  needs an end, where it said that an expression was missing.
