### Changed

- `hew check` and builds of a program that imports a standard library module
  are a little faster: Hew checks only the library functions that the program reaches,
  in every module instead of only the ones each program loads.
