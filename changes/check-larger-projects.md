### Changed

- `hew check` and builds of larger programs use less processor time, because
  the compiler no longer searches the whole program for each library function
  and method call. Checking a 28,000-line project takes about a quarter of
  the processor time it did.
