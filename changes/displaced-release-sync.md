### Changed

- Replacing or removing a value in a `Vec`, `HashMap`, `HashSet` or `Rc` inside
  a function that can wait costs less when releasing the old value runs no code
  of yours and cannot wait, as with strings and plain records. Closures, trait
  objects, streams, sinks and types with a `close` are released as before. Two
  example programs run about a quarter fewer instructions.
