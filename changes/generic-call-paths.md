### Fixed

- `hew check` and `hew build` finish on generic functions that call each other
  along very many paths, such as a recursion that passes copies of its
  arguments in different orders. The checker followed every path before, and
  could use all of the memory.
