### Changed

- Messages to actors cost less when they carry plain values, such as records of
  numbers, or need no reply. A pool that asks workers with small records takes
  about 7% fewer instructions, and one-way sends about 9% fewer.
