### Changed

- Actor request-reply and task-switching turns do less per-park bookkeeping,
  reducing total instructions by 4.2% on the worker-pool benchmark and 2.0% on
  the HTTP service benchmark.
