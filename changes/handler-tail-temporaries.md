### Fixed

- A `handle` block may end in an expression that makes a temporary value, as in `handle _ { f"{names[0].len()}" }`. It stopped the compiler with an internal error.
