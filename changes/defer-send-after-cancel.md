### Fixed

- A `defer` in a cancelled function now runs to its end when it sends a
  message, as with `mailbox(leases, on_full: .Reject).release(id)`. Such a
  message from an actor that `terminate` ended used to be lost, together with
  the rest of the `defer`, and one sent after a `scope within` deadline was
  refused. An actor that such a `defer` starts now runs too, and a generator
  that it reads yields to its end.
