### Fixed

- `hew fix` and editor quick fixes can now apply the `is_empty()` suggestion
  for length comparisons. They keep the receiver and skip edits that would
  remove a comment.
- `hew explain len_zero` suggests `len_zero_comparison`. Lint searches accept
  hyphens as well as underscores, and a qualified method name no longer
  prompts suggestions for unrelated error codes.

### Changed (breaking)

- `len_zero_comparison` now also warns on `HashMap` and `bytes`. Builds that
  deny the warning may need to use `is_empty()`.

### Documentation

- The language guide now describes the index returned by `string.find` in
  Unicode scalars.
