### Changed

- A message handler that never waits runs directly, without the setup that a
  waiting handler needs. A program that sends many one-way messages takes about
  18% fewer instructions, and a worker pool about 10% fewer.

### Fixed

- In the browser, a handler that calls `terminate` on its own actor and then
  returns without waiting now delivers its reply, as it does natively. The
  caller got `Dead` instead.
