### Fixed

- A child that waits with `restarted` on a nested supervisor above it, while
  that supervisor stops it for a group restart, no longer hangs the program.
  The child is ended at once and the restart finishes.
