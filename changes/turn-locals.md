### Changed

- Actor request-reply and task-switching turns do less per-park bookkeeping,
  reducing total instructions by 6.6% on the worker-pool benchmark and 3.0% on
  the HTTP service benchmark.
