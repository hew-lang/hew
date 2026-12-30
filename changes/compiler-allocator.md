### Changed

- On Linux, `hew` uses the mimalloc memory allocator. Checking a small program
  takes about 10% less CPU, and compiling one about 6% less, linking included.
