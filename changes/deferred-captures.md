### Fixed

- A `defer` in a `fork` or a call-once closure can use a captured string, list
  or other owned value. The compiler stopped with an internal error.
