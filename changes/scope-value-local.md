### Fixed

- A `scope` block or its `handle` block can have a local of the enclosing code
  as its value while later code still uses that local. Before, `let r = scope {
  work() } handle failure { fallback };` followed by a use of `fallback` stopped
  the compiler with an internal error, and `scope { kept }` was refused as a
  use after a move.
