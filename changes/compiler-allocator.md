### Changed

- On Linux, `hew` uses the mimalloc memory allocator, and on every platform it
  no longer counts its own allocations as a running program does. Compiling a
  small program takes about 10% less CPU, linking included.
