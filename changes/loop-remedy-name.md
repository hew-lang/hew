### Fixed

- The help for looping over a generator that a function only borrows names the
  parameter, as in `consume g: Generator<string, ()>`. It named a variable of
  the compiler's own.
