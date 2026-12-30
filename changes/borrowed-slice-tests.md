### Changed

- Direct `starts_with`, `==`, and `!=` tests on temporary `string` slices with a side-effect-free other operand now borrow the slice in place instead of allocating a temporary copy on both native and browser sandbox execution.
