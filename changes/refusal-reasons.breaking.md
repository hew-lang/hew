### Source changes

- `ActorError.Refused` carries the reason a call was refused. Code that builds
  the error passes a string: `ActorError.Refused("denied")`. A `match` on
  `.Refused` still compiles; write `.Refused(reason)` to read the reason.

### Behaviour changes

- The text an interceptor gives to `call.refuse` reaches the caller, on this
  node or another. It used to go only to the log and traces. Check that those
  texts say nothing a caller should not learn.
