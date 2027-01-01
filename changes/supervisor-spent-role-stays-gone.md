### Fixed

- A `permanent` child that is asked to end while its supervisor has no restart
  left stays gone when it crashes before its end is over. If a stop of the
  supervisor was waiting for the crash of a sibling, the role could read as
  returning again.
