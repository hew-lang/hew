### Fixed

- `hew live` asks for a restart when an edit changes the `hash` or `eq` of a
  type that a map or set has as its key, or a function either of them calls.
  Before, it applied the edit, and maps the program already had could miss the
  keys they held.
