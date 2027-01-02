### Changed (breaking)

- A program whose `main` has returned ends when only the shutdown could still
  move it, also if a call or the stop of a supervisor is what waits for it.
