### Changed (breaking)

- If the supervisor of a `children` set ends while `spawn sup.set { … }` is in the
  new member's `init`, and that `init` fails all the same, the start answers
  `Faulted` instead of `Stopping`. That is so for a panic in its cleanup and for
  a deadline of its own that had already passed.

### Fixed

- A panic in the cleanup of a cancelled `init` or `#[on(start)]` hook is reported
  and sets the exit status also when a supervisor was starting the actor. It was
  lost when a `terminate` or a shutdown cut the start of a supervisor, a restart
  or the start of a set member.
