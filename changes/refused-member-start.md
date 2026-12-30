### Fixed

- A `spawn` into a supervisor's set that waits behind a group restart when the
  supervisor is stopped always answers `.Stopping`. It could answer `.Ok` with
  an actor that was already being stopped.
