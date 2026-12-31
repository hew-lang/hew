### Fixed

- `monitor` and `link` from another node hear how an actor ended when it ends
  during the call. A `monitor` heard that the actor was lost, and a `link`
  treated the end as a lost connection.
- `monitor` on an actor that is still closing its resources reports a crash if a
  close fails. It could report a clean stop.
