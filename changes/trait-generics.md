### Added

- `impl<T: Bound> Trait for T` implements a trait for every type that meets the
  bound. Only the package that defines the trait can write one, and it
  conflicts with every other impl of the trait at the same trait arguments. A
  dot call prefers the type's own methods.
- A trait method guarded by `where Self: ..` can be called through a `dyn` that
  names the bound, as in `dyn (Shape + Clone)`.

### Changed (breaking)

- A trait method with a `where Self: ..` clause can be called through `dyn`
  only when the `dyn` type itself names the bound. A type that does not satisfy
  the clause can become a trait object of the trait again.
- A call that uses an impl whose conditions its type does not meet is refused
  with `E_TRAIT_BOUND` at the call.
- `hew check` refuses a call that needs more than 1,024 versions of generic
  actors, or of generic actor methods, as `hew build` does.
- A wait that `#[nowait]` forbids has the code `E_NOWAIT_SUSPENDS`.
  `TypeErrorKind` gains `NowaitSuspends` and `ClassError` gains
  `ImplConditionUnmet`.

### Fixed

- A default that uses `==` is refused at the call that needs `Eq`, not at the
  impl that inherits it.
- A type whose only copy is its own `Clone`, such as one that holds a closure,
  can be cloned through `T: Clone`.
- A closure held in a generic record no longer crashes the compiler.
- Checking a deep chain of generic calls no longer takes cubic time.
- `vec.min` and `vec.max` run an authored `Clone` once for the item returned,
  not once for each comparison.
- A name from a refused import is no longer also reported as undefined, and an
  output path that cannot be written is named.
