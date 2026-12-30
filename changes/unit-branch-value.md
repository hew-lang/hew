### Fixed

- A generic function whose type parameter is `()` now compiles when it uses
  the result of an `if`, `match` or block, or returns a variable.
- In the browser playground, replacing or clearing a character held in a
  collection no longer stops the program with an internal error when another
  copy of that character is in use. A bounds fault now names an index beyond
  2^53 exactly.
