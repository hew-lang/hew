### Changed

- Hew starts faster on small programs by checking ordinary functions and methods
  in the bundled standard library as the program needs them. Checking a standard
  library source file directly still checks every body.
- Linker names for closures and generators now follow their position within the
  enclosing function. Editing an unrelated function no longer renumbers them.
