### Fixed

- An enum case without a value accepts written type arguments, as in
  `Option<string>.None`. It ended in an internal compiler error, and the
  arguments on your own enums weren't checked.
- After `import "shapes.hew";`, enum cases with values and associated functions
  can be reached through the file's module name, as in `shapes.Shape.Full(3)`.
  The compiler said that the module had no such value.
