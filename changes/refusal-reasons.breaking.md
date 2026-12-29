### Source changes

- `ActorError.Refused` carries the reason a call was refused. `.Refused =>` in a
  `match` no longer compiles. Write `.Refused(reason)`, or `.Refused(_)` when the
  reason does not matter. Code that builds the error passes a string:
  `ActorError.Refused("denied")`.

### Behaviour changes

- The text an interceptor gives to `call.refuse` reaches the caller, on this
  node or another. It used to go only to the log and traces. Check that those
  texts say nothing a caller should not learn.
