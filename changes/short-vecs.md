### Changed

- Programs that make many short lists run faster. A list literal, a short
  slice, or the result of `split` or `lines` keeps up to 64 bytes of elements
  with the list itself, which saves an allocation. A merge sort takes about
  40% fewer instructions.
