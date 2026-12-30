### Fixed

- On Windows, a debugger can read an actor's fields, a closure's captured
  values and the locals of a function that waits. It used to call them
  unavailable.
- On Windows, a debugger's stack trace names the code that starts a handler
  instead of giving it a neighbouring function's name.
- On Windows a local shows its value from the first instruction of the line
  after its `let`.
