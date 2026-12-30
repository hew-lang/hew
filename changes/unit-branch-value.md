### Fixed

- A generic function that uses the result of an `if` or `match`, or returns a
  variable, now compiles when its type parameter is `()`.
- In the browser playground, replacing or clearing a character held in a
  collection no longer stops the program with an internal error when another
  copy of that character is in use.
