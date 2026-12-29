### Changed

- Overwriting or removing ordinary values in `Vec`, `HashMap`, `HashSet`, and
  `Rc` inside suspending functions drains the displaced owner synchronously
  instead of allocating a cleanup continuation, reducing allocations and
  instruction count.
