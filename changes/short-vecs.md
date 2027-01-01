### Changed

- Programs that make many short lists run faster. A list literal, a short
  slice, or the result of `split` or `lines` keeps up to 64 bytes of elements
  with the list itself, which saves an allocation. A merge sort takes 37%
  fewer instructions. An empty list of small elements takes up to 32 bytes
  more.
