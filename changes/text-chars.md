### Changed

- A program that walks or builds text by character takes about 40% fewer instructions.

### Changed (breaking)

- The fields of `StringIter` are private.

### Fixed

- A trait method for `string` with the name of one of the type's own methods,
  such as `iter` or `first`, crashed the compiler when a program called the
  type's own method.
- A method that is private to another module no longer hides a trait method of
  the same name, and is no longer suggested for a misspelled name.
