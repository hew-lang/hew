### Added

- `process.start(command, group: true)` starts a child in its own process group. Stopping or
  releasing the child, or the child exiting, ends every process in the group.
  Windows refuses it.
- `hew env --link-args` prints the runtime library and system libraries that a C
  program links with an object from `hew build --emit-obj`.
- A range becomes an iterator with `into_iter()`, so `(0..n).into_iter()` can be
  passed to `work.map` or used as any iterator.

### Changed (breaking)

- The C function `hew_process_start` takes the options, environment and process
  group that `hew_process_start_with_options` took, and replaces it.

### Fixed

- An assignment written as a `match` or `select` arm, such as `.None => x += 1`,
  is reported as one, with a fix that adds the braces. `hew fix` used to insert a
  comma.
- The crash report of an actor that ends because a linked actor crashed names
  that actor.
- A `var` parameter of a type that cannot be copied, such as a generator, no
  longer stops the compiler with an internal error when the body has an `if` or
  a loop. Replacing such a parameter inside a loop is an ownership error.
