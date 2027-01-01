### Changed

- One-way mailbox sends and repeated actor calls run with less runtime
  overhead. A fan-out of one-way sends takes about 24% fewer instructions,
  a worker pool about 13% fewer, and a key-value store workload about 6%
  fewer.
