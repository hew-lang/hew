### Changed (breaking)

- A stop or a terminate reaches a supervised role in the cases where a restart
  delay or an earlier stop used to hide it, and a `transient` nested supervisor
  restarts after a `terminate`. See
  [BREAKING.md](../BREAKING.md#behaviour-changes).

### Fixed

- When a member of a `children` set faults in `init` while its group restarts,
  the children after it start again. They stayed down, and a program that waited
  for one could not finish.
- `stop` waits for the rebuild of a nested supervisor whose child crashed before
  the parent had taken the new subtree in. It cut the rebuild, so a program that
  had recovered could exit with status 1.
- A program whose replacement `init` awaits a task that starts a member of its
  own supervisor is reported as a stall at its end. It hung with no report.
- `stop` answers a member start `Stopping` when the `init` of a restarting child
  waits on it, whenever the stop comes and also from a supervisor above. A stop
  that came after the start, or reached a nested supervisor, waited for ever.
- A supervised actor whose replacement panics in `init` reports the panic.
- Trace events and crash reports name a supervisor by its type. A crash
  report always gives the full path from the top-level supervisor, also while
  the parent restarts or stops the subtree.
- A host program that shuts the runtime down no longer has its `permanent`
  children rebuilt as they stop.
- A program that is stuck behind a stop always reports its stall. The report
  could be missed when another call used the supervisor at that moment.
