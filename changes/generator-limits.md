### Changed

- On Linux and macOS, the system itself refuses sockets and new processes to a
  running `[[generate]]` program, whatever code asks for them.

### Fixed

- A `[[generate]]` program can't call `sign.generate()`: a fresh random key
  differs on every run, so the files it writes would too.
