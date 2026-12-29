### Changed (breaking)

- `ActorError.Refused` carries the reason given to `call.refuse`, for calls,
  streams and callers on other nodes. Match `.Refused(reason)` to read it. Code
  that builds the error passes a string.
