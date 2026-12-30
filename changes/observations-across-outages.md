### Changed (breaking)

- A monitor or link on a named actor of another node keeps the grant it was
  made under while it lasts, also after the handle is gone. It counts toward
  `HEW_NODE_GRANT_LIMIT`.

### Fixed

- When a connection between nodes drops and comes back, a monitor reports how
  its target really ended. Before, it could report `MonitorLost` if the program
  no longer held the target's handle, or if a named target had ended while the
  connection was down.
- An actor linked to one on another node no longer crashes when the connection
  returns if the other actor stopped cleanly or unlinked in the meantime. If
  the other actor crashed, the link reports that crash and not a partition.
