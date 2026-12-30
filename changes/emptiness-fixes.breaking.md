### Behaviour changes

- If you deny `len_zero_comparison` or treat warnings as errors, an emptiness
  test on a `HashMap` or `bytes` can now stop the build. Run `hew fix` or
  change `m.len() == 0` to `m.is_empty()` and `buf.len() > 0` to
  `!buf.is_empty()`. To keep a particular comparison, put
  `// hew:allow(len_zero_comparison)` on the line above it.
