### Added

- Every type that implements `Iterator` has all the iterator methods, with no
  import: your own types, generators, streams and strings as well as collections and
  ranges. Before, each iterator type had its own selection of them.
- A closure passed to a method of a blanket `impl<T: Bound> Trait for T` no
  longer needs its parameter types written out.
- `Pattern.capture` takes a group's index or its name.
- `template.Ctx.set` takes any value that implements `Display`.

### Changed (breaking)

- `std.iter` has only methods: `iter.map(it, f)` is `it.map(f)`.
- `scanner.Scanner` is an iterator of its lines or words.
- `std.text.regex`, `std.text.template`, `std.time.datetime` and
  `std.encoding.xml` lose functions that repeated another one.

### Fixed

- A generator can use a trait that a blanket impl gives every iterator when one
  of the trait's methods returns `Self` inside another type.
