### Changed (breaking)

- `ActorError.Refused` carries the reason given to `call.refuse`, for calls,
  streams and callers on other nodes. Write `.Refused(reason)` or
  `.Refused(_)` where a program matches it.
  =======
- The wire field qualifier `since N` and the `min_version` argument of
  `#[wire(...)]` are removed, and an unknown argument on a wire type is refused
  with `E_ATTRIBUTE_ARGUMENT`. `hew wire check` compares schemas by shape.
  > > > > > > > origin/main
