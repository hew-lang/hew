### Fixed

- Releasing the last owner of an `Rc` is about as fast as in 0.14 again. Since
  0.15.0-rc1 a loop that built and released a short `Rc` chain each turn ran
  about three times slower. Long chains still release without using native
  stack for each cell, in the same order.
