### Fixed

- `terminate` ends a handler that spends its time in closes, such as a loop
  that takes ready items from a stream and releases a resource for each. The
  handler could go on for seconds, or for good when it never waited.
- `terminate` is no longer lost when a generator that the handler read earlier
  had given way to other work in a `close`. The handler slept or waited on as
  if nothing had been asked.
- A generator can be read again after a deadline ended a read while the
  generator was in a `close`. The program could end without a message (abort).
