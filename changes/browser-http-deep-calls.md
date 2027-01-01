### Fixed

- Deep recursion in a program that uses HTTP in a page now runs `defer`,
  resource cleanup and supervisor restarts in Chromium and Firefox too, when
  the browser compiler built the program.
