### Changed

- A message handler that never waits runs directly, without the setup that a
  waiting handler needs. A program that sends many one-way messages takes about
  18% fewer instructions, and a worker pool about 10% fewer.
