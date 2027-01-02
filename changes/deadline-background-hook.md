### Fixed

- A program whose shutdown deadline arrives no longer waits for the stop or
  crash hook of a `#[background]` actor. It could hang until the hook returned
  when the stop came while the supervisor of such an actor was still starting,
  or while a requested stop of that supervisor was under way.
