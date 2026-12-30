### Changed (breaking)

- Set members started together join their set, and so take their stop order,
  in the order their `init` finishes rather than the order their starts began.

### Fixed

- A set member's `init` no longer holds up the rest of its supervisor. While
  one member's `init` waited, every other start in the supervisor waited too,
  and a crashed sibling was not restarted: calls to it answered `Restarting`
  until that `init` returned. A member whose `init` started another member of
  the same supervisor, or waited for a sibling's restart, never finished.
  Members now join their set as their own `init` returns, in that order,
  natively and in the playground.
- A restart whose replacement's `init` waits, through a call to another
  actor, on work that cannot arrive is reported as a stall at the program's
  end. The program kept running with no report.
- A replacement's `init` that starts a member of its own supervisor directly
  now waits idle and is reported as a stall at the program's end. The
  supervisor kept rerunning its turn, using the processor, and the program
  never ended.
- In the playground, a member built while its supervisor stops runs its own
  stop hooks within its declaration's `stop:` bound, as natively. It ended
  without them.
