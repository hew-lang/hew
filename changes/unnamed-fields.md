### Added

- The fields of a type such as `type Span(i64, i64);` can be used. `span.0`
  reads one, `span.0 = 4` replaces it through a `var`, and `let Span(a, b) =
span` takes both apart, as do `match`, `if let`, `let … else` and `for`.
  `:?` renders the value as `Span(1, 2)`. Before, such a value could be built
  but not read. In the editor, hover, completion, go to definition and find
  references work on these positions.
- A vector may hold values that contain a function, such as a record with a
  callback field, a variant, a tuple or an `Option`.

### Fixed

- `span[0]` on a type with unnamed fields or on a tuple offers `span.0` as its
  fix, and `span[i]` says that the position must be known when the program
  compiles.
