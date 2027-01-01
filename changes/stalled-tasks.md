### Fixed

- A program whose only remaining work is a forked task that waits for something
  that cannot arrive, such as room in a pipe nobody reads, now reports "program
  cannot finish" and exits 1. It hung before, except under `--deterministic`.
- A task inside a generator that an actor keeps now counts as that actor's work
  after the handler that started it returned: the stall and shutdown reports
  name the actor, and a shutdown deadline or a second signal ends it. The
  program ignored both before. In a program with a `#[background]` actor, the
  program now waits for such a task instead of ending without it.
