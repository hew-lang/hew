### Fixed

- `hew fmt` keeps a list on several lines when an item has type arguments, as
  in `make<A, B>(x)`. It joined the list onto one line.
- `hew fmt` formats a record whose `..base` has a comment beside it or fields
  after it, and `82 .e7`, a field named like an exponent. It refused these files.
