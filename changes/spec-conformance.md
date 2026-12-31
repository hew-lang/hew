### Changed (breaking)

- An `if`, `if let` or `match` statement whose branch would drop a value is
  `E_BLOCK_STATEMENT_VALUE`, the rule other block statements already follow.
- A handler whose parameter or reply type can never be sent, such as `Rc<i64>`,
  is `E_NOT_SEND` at its declaration, not only where it is called.
- A second `#[on(crash)]` hook is `E_DUPLICATE_HOOK`; it used to be accepted.
- A function declared `-> Never` must not reach its end.
- An unknown attribute on an `import` or a `macro` is `E_UNKNOWN_ATTRIBUTE`; it
  used to be ignored.
- A macro pattern whose capture can be followed by a token it does not permit is
  refused when a repetition stands between them, too.
- `value is TypeName` is gone. It was always true.

### Fixed

- A call of a function declared `-> Never` ends its path, as `panic` does, so it
  needs no unreachable value after it.
- A repeated or unknown field in a `mailbox` block, and a field number or
  `optional` on a type that is not `#[wire]`, give one error that says so
  instead of a string of syntax errors.
- The error for `is` on something other than an actor reference no longer calls
  an `Rc` or a resource a value type.
