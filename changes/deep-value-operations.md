### Fixed

- Comparing, hashing or printing with `{:?}` a value nested very deeply, such
  as a chain of 300,000 records that each hold the next in a vector, no longer
  overflows the stack.
