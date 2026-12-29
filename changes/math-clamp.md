### Changed (breaking)

- `math.clamp` works for any ordered type, such as `u8`, `f64` or `duration`,
  and returns the value itself. Reversed bounds panic. `math.MathError`, which
  only `clamp` returned, is gone.
