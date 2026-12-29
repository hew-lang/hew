### Changed

- An actor that waits for another costs less. The runtime checks that a
  handler's stack may be set aside each time it waits, and now remembers what
  that check found instead of walking the whole stack again. An HTTP job
  service runs about 22% fewer instructions, and a loop of small actor calls
  about 46% fewer.
