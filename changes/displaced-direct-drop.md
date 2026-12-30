### Changed

- Overwriting or removing ordinary values in `Vec`, `HashMap`, and `HashSet`
  stages small elements on the stack and drops compiler-certified ordinary
  displaced values directly without boxing a release cursor, substantially
  reducing allocations and instruction count.
