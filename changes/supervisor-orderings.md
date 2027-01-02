### Fixed

- A crash counts as recovered only once its child is back. When restarts of a
  group overlapped and a child that waited out its `backoff` was asked to end,
  a crash could count although no replacement had started, and the program could
  exit 0 instead of 1.
- When a program ends while a supervisor is being rebuilt, a child of the new
  supervisor that crashes is not restarted any more, and calls to it answer
  `Dead`. Nothing waited for that supervisor, which ended right after. If its
  hook answers `Escalate` and the child is `temporary`, the crash is accepted in
  every order of events; it could fail the run.
- A child that fails while a stop waits reads as returning if a supervisor
  beside it has been asked to stop too and its end will bring the group back. It
  read as gone until that stop was carried out.
- A child that fails below a supervisor that is ending reads as gone at once,
  also while a stop further up waits. It could read as returning if a sibling of
  that supervisor's child had crashed too, though nothing would restart it.
