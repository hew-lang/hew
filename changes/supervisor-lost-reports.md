### Fixed

- A supervisor that gives up always says so, on stderr and in traces. When a
  `terminate` arrived at the same moment, the report could be missing.
- A nested supervisor that gives up has a `supervisor_escalate` trace event also
  when its parent leaves it down.
- A nested supervisor whose restart was cancelled because the program is ending
  no longer counts against its parent when it gives up. The parent could give up
  too and stop children that still had work.
