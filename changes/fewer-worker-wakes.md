### Changed

- Actors that exchange many small messages use less CPU time on machines with many cores. The runtime now wakes one idle worker at a time to look for work, and that worker wakes the next one if more is waiting.
