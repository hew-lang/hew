### Fixed

- A SIGTERM that reaches a program just as it finishes no longer kills it
  before its last output and its exit status. A second signal still ends it at
  once.
