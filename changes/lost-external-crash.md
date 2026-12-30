### Fixed

- A crash asked for from another thread, such as a call refused by the
  receiver's `#[max_heap]`, is no longer lost when the actor is just becoming
  idle. It was recorded as a clean stop: nothing reported it, and a program
  with no other failure exited 0.
- `restarted(role)` right after a call answered `Trapped` because of the
  receiver's `#[max_heap]` waits for the replacement. It could return before
  the supervisor knew of the crash, so the next call was answered `Dead`.
