### Fixed

- Traces record every `crash` and `stop` of an actor. They left out the crash of
  an actor with a `#[on(stop)]` hook and most requested stops. A nested
  supervisor that gives up records `supervisor_escalate` again.
