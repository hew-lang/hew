### Fixed

- A `match` guard or the source of a `select` arm may end in parentheses, as in
  `n if !(ready) =>`. The compiler took `(ready) =>` for a closure in the old
  `(params) => body` form.
