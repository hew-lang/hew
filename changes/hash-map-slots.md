### Changed (breaking)

- Entries of a `HashMap` or `HashSet` are placed by every bit of the key's hash.
  The order in which a loop, `keys()` and `values()` visit them differs from
  earlier versions; it is still unspecified, and still the same on every run and
  in the browser.

- The C function `hew_string_hash_fnv1a` is replaced by `hew_string_hash`, which
  takes the state to start from.

### Fixed

- Filling one large `HashMap` or `HashSet` from a loop over another no longer
  slows down with the square of its size. Copying 1.4 million integer entries
  this way took 68 seconds and now takes half a second. Keys whose hashes share
  their low bits, such as whole numbers stored as `f64`, had the same problem.
