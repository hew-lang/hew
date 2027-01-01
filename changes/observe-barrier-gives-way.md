### Fixed

- `observe.barrier()` lets other tasks and actors run while it waits. It held
  its worker, so with one worker, or when the handler it waited for needed
  that worker, it ended in `ObserveError.TimedOut` after 30 seconds.
