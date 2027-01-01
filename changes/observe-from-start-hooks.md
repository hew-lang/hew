### Fixed

- `link`, `monitor` and `unlink` act for the actor whose code calls them in
  `init`, in an `#[on(start)]` hook and in a task the actor forks. They acted
  for the actor that spawned it, so that actor received the notice or the
  crash, and answered `LinkError.NoContext` when `main` did the spawning or a
  task made the call.
