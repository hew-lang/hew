### Changed (breaking)

- If the supervisor of a `children` set ends while `spawn sup.set { … }` is in the
  new member's `init`, and the cleanup of that `init` panics, the start answers
  `Faulted` with the panic instead of `Stopping`.

### Fixed

- A panic in the cleanup of a cancelled `init` or `#[on(start)]` hook is reported
  and sets the exit status also when a supervisor was starting the actor. It was
  lost when a `terminate` or a shutdown cut the start of a supervisor, a restart
  or the start of a set member.
