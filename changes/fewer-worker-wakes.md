### Changed

- Programs whose actors exchange many small messages use less CPU time on machines with many cores, up to half. The runtime now wakes one idle worker at a time to look for work, and that worker wakes the next one if more is waiting.
- A turn that starts many long computations spreads them over more workers, so they finish sooner. A worker that already has computations under way now leaves queued ones to workers that sleep.
