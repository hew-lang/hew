### Fixed

- A scope that forks, such as `main` or a long-running handler, no longer
  keeps every finished child until it exits. Each `fork`, awaited or
  discarded, held its task and result, about 600 bytes, so a service that
  forked actor calls grew without bound, and an actor with `#[max_heap]`
  failed with `HeapExceeded` once finished forks filled its budget. A child
  now leaves its scope as soon as it has finished and its handle is gone,
  even while the scope forks nothing more.
- In the sandbox VM, a `close` that fails on a discarded `fork` result fails
  its scope, as it does natively, and reaches the scope's `handle failure`.
  The VM lost the fault.
