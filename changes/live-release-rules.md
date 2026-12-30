### Fixed

- `hew live` asks for a restart when an edit adds or removes the `close` or the
  `Clone` of a type that running actors hold. Before, it applied the edit, and
  the program could abort when it replaced or copied a value it already held.
