### Fixed

- A pipe written with a generator or function type, such as
  `Sink<Generator<string, ()>>`, takes any value a parameter of that type
  takes. The compiler stopped with an internal error.
