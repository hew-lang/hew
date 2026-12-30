### Fixed

- A failed generic method lookup suggests visible traits that declare the
  method. A misspelt bound gets the advice at the bound.
- An out-of-scope name points back to its binding. A failed machine declaration
  no longer makes valid constructors look wrong. A closure's parameter contract
  comes before errors in its body, and a consumed value gets no move advice.
- The checker identifies unsupported vector reads, reserved inherent impls
  and lambda actors that capture their own handle.

### Changed (breaking)

- Compiler clients now receive ownership errors from the public checking
  functions. HIR contract failures and physical layout limits have distinct
  diagnostic channels. See [migration notes](check-diagnostics.breaking.md).
