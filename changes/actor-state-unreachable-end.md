### Fixed

- An actor handler that takes a state field and then returns or panics on
  every path no longer has to put the field back at an end it never reaches.
  Each `return` is still checked.
- `Vec<()>` can be indexed and sliced directly, as it already could be in
  generic code.
