### Changed (breaking)

- A test without `#[real_time]`, and a program under `hew run --deterministic`,
  is also stopped while it runs if it reaches the network, a process, standard
  input, a descriptor or a signal. See
  [BREAKING.md](../BREAKING.md#behaviour-changes).
