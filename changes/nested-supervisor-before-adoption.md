### Fixed

- While a nested supervisor starts, a child whose restart budget is already
  spent is reported as `Restarting`, as it is once the subtree runs, because
  the parent can still bring it back. It was reported as `Dead`, for good.
- A child that crashes while its supervisor is still starting no longer reads
  parts of the supervisor that are being written.
