### Fixed

- A generic type that holds itself with other arguments, such as
  `type Chain<A, B> { first: A; second: B; rest: Vec<Chain<B, B>>; }`, is
  `Send`, `Sync`, `Clone` and so on when its parts are. The compiler could
  refuse `Chain<i64, (i64, i64)>` although it reaches only two types.
