### Fixed

- The checker reports vector reads that the compiler cannot build, inherent
  methods on built-in types, and lambda actors that capture or call their own
  handle, each at the place in the source. These used to appear only after type
  checking, or as a compiler fault.
- `hew check` refuses an enum with more cases than the compiler can represent,
  as `hew build` does.
- Building a source with nothing to compile says how to export a function or
  check a library.

### Changed (breaking)

- `hew_compile::check_file` and `check_program` also check ownership and
  effects. Broken compiler contracts and layout limits have their own
  diagnostic codes. See the
  [migration notes](check-diagnostics.breaking.md).
