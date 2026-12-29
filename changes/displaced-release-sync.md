### Changed

- Replacing or removing a value in a `Vec`, `HashMap`, `HashSet` or `Rc` inside
  a function that can wait costs less when the old value has no `close`. Two
  example programs run about a quarter fewer instructions.
