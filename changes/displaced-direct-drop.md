### Changed

- Replacing or removing an item in a `Vec`, `HashMap` or `HashSet` no longer
  allocates when releasing the old value runs no code of yours and cannot wait,
  as with strings and plain records. Programs that sort, count words or keep a
  cache run 21 to 44% fewer instructions.
