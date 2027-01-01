### Fixed

- An actor whose `init` or `#[on(start)]` hook fails tells its links and
  monitors that it crashed. Links heard nothing, and a monitor received
  `DownReason.Terminated`.
