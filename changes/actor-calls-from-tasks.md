### Changed

- Tasks and `main` no longer share a lock when they call actors or wait for tasks. A pool of actors called from 32 tasks on 32 workers runs three times as fast and uses 60% less CPU.

### Fixed

- A wait cycle through an actor's stream could hang a program that had other work, when a forked task ended at the wrong moment. It is now always reported as `CrashKind.WaitCycle`.
