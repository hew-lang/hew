### Fixed

- `restarted(sup.child)` now also waits when failures of other children already
  exceed the supervisor's restart budget. It used to return for a child that
  the supervisor was about to stop, and the next call to it failed. A
  `stop` that waits for a child's replacement counts as well.
- A supervisor that gives up always says so, on stderr and in traces. When a
  `terminate` arrived at the same moment, the report could be missing.
- A nested supervisor that gives up has a `supervisor_escalate` trace event also
  when its parent leaves it down.
- A nested supervisor whose restart was cancelled because the program is ending
  no longer counts against its parent when it gives up. The parent could give up
  too and stop children that still had work.
