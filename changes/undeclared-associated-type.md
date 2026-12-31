### Fixed

- An `impl` that names an associated type its trait does not declare, such as
  `type Output` in `impl Add for Point`, gets an ordinary error. The compiler
  reported an internal error before.
