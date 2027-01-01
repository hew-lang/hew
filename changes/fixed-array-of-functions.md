### Fixed

- A fixed array can hold functions, as in `let steps: [fn(i64) -> i64; 2] =
  [|x| x + 1, double];`. Each such array ended in an internal compiler error,
  and so did a repeat such as `[|x| x + 1; 3]` for a list of functions.
