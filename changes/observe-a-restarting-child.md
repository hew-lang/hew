### Fixed

- `monitor` and `link` on a supervised child no longer fail with a send error
  when two children in a row end just as the call looks for one. From another
  node, they no longer report a crashed child as stopped when its replacement
  starts during the call.
