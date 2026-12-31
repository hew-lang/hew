### Changed

- Messages to actors cost less when they carry plain values, such as records of
  numbers, or need no reply. A pool that asks workers with small records takes
  about 6% fewer instructions, and one-way sends about 10% fewer.
