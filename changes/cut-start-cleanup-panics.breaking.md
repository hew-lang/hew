### Behaviour changes

- A panic in a `defer` or a `close` that runs because a `terminate` or a shutdown
  cancels an actor's `init` or `#[on(start)]` hook now counts when a supervisor
  was starting the actor. The program reports it and exits 1, where it could
  exit 0 without a word. If the supervisor of a `children` set ends meanwhile,
  `spawn sup.set { … }` answers `Faulted` with the panic instead of `Stopping`.
  Without such a panic it still answers `Stopping`. A program that wants to
  ignore a failed cleanup handles it there, before it panics.
