### Changed

- `hew run` and `hew build` rebuild a large program faster after an edit,
  because they reuse the machine code of the parts that did not change.
- The compiler builds large programs faster. After an edit, a program of
  26,000 lines builds in about a quarter less time.
