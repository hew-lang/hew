### Changed (breaking)

- A constant is computed as the running program computes the same expression.
  A constant that mixed integer widths could have another value without an
  error. See BREAKING.md.

### Fixed

- A constant can use `%` on floats, and a `<<` in a constant drops the bits
  that leave the type, as it does elsewhere. Both were refused.
