### Changed

- Long functions compile faster. The compiler listed the variables that hold a
  value afresh at every step of a function, so its time grew with the square of
  the function's length. An unoptimized build of a program whose `main` has
  3,200 lines takes 3.7 s, down from 8.1 s.
