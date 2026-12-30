### Fixed

- `hew check` and `hew test` now identify private functions and constants
  used from another module, including in tests. They point to the
  declaration and suggest adding `pub` when it belongs to your package.
- Using another module's private function as a value, such as
  `tools.helper` without a call, reports that it is private instead of
  stopping the compiler with an internal error.
