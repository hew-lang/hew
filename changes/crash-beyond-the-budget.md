### Fixed

- In a `rest_for_one` or `one_for_all` supervisor, a crash that no restart is left
  for no longer counts as one that restarts its siblings. While its
  `#[on(crash)]` hook runs, `restarted` on a running sibling returns at once and
  `stop` on one takes effect at once. Both waited for the hook. A `stop` of a
  permanent sibling needs a restart too, so the supervisor then gives up without
  waiting for the hook.
