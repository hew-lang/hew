### Changed (breaking)

- `ActorError.Refused` carries the reason given to `call.refuse`, for calls,
  streams and callers on other nodes. Write `.Refused(reason)` or
  `.Refused(_)` where a program matches it.
