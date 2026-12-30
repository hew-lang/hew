### Fixed

- An `#[on(crash)]` hook that assigns a state field the failed turn left empty
  no longer closes a value that never existed.
- An actor can call one of its own generic methods while a state field the
  method does not use is moved out. The compiler stopped with an internal
  error.
