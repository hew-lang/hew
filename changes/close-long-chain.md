### Fixed

- Releasing a long chain of values that run a `close` takes no stack for each
  link. A chain of some 50,000 `Rc` cells, lists, maps or `dyn` values that
  each ran one ended the program with a stack overflow.
