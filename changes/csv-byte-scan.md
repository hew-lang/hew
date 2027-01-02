### Changed

- `std.encoding.csv` parses faster: a program that reads and joins two large tables took 0.12 s where it took 0.21 s. `Table.get` no longer copies the row it reads from.
