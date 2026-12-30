### Changed

- Splitting a string on a one-byte separator such as `,` is faster. A program
  that splits the rows of a CSV file runs about 6% fewer instructions.
