### Changed (breaking)

- `std.net.ipnet` applies the same address rules inside a CIDR as outside one.
  It refuses leading zeros in IPv4 octets, and an IPv6 `::` that stands for no
  group.
