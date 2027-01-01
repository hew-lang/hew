### Fixed

- A pattern can name the enum of a case inside a named field, as in
  `Cell { held: Shape.Sized(size), .. }`. The compiler stopped with an internal
  error unless the case was written `.Sized(size)`.
