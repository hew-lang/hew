### Changed (breaking)

- Every NaN reads as one value: `to_bits()` returns `0x7FF8000000000000`,
  `is_sign_negative()` is false, `math.total_cmp` puts NaN last and equal to
  itself, and any two NaNs match in structural `==`, `HashMap` keys and
  `HashSet`. The sign used to depend on the processor and on constant folding,
  so a set could hold two NaNs and a sort could put NaN at either end.

### Fixed

- A method such as `to_bits` or `abs` on a variable that a float literal
  initialized no longer stops the compiler with an internal error when its
  result meets a whole-number literal, as in `x.to_bits() == 5`.
