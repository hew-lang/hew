### Changed

- The compiler checks larger programs faster. A call whose closure takes an
  associated type, such as `pick(items.iter(), |x| x + 1)` for
  `fn pick<I: Iterator>(it: I, f: fn(I.Item) -> i64)`, no longer costs more the
  longer the program is: 200 of them in a program of 400 functions add 0.4 s to
  `hew check`, down from 4 s. The same goes for a method that a blanket impl
  gives a built-in type.
