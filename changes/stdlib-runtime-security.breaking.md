### Source changes

#### Standard library API

**`std.net.broadcast_except` has been removed.** It wrote synchronously to
every open TCP socket in the process across actor boundaries. Track
connections explicitly inside an owning actor (for example, a hub actor
holding a list of peer channels or actors) instead of broadcasting across
the process-global socket table.

### Behaviour changes

#### Standard library API

**`std.net.ipnet.is_private()` and `is_loopback()` cover more ranges.**
`is_private()` also returns `true` for these ranges, which the public internet
doesn't route:

- IPv4 link-local (`169.254.0.0/16`), this host (`0.0.0.0/8`), carrier-grade
  NAT (`100.64.0.0/10`), protocol assignments (`192.0.0.0/24`) and benchmarking
  (`198.18.0.0/15`)
- IPv6 `::`, unique local (`fc00::/7`), link-local (`fe80::/10`), site-local
  (`fec0::/10`) and local NAT64 (`64:ff9b:1::/48`)

Both functions look at the IPv4 address inside an IPv4-mapped, IPv4-compatible,
NAT64 or 6to4 IPv6 address, so `is_loopback("::ffff:127.0.0.1")` is `true`. A
program that used `is_private()` to mean only RFC 1918 can test those three
ranges with `ipnet.cidr_contains`.

### Native, ABI and wire changes

**`hew_tcp_broadcast_except` has been removed from the C ABI.** Native callers
must remove any direct binding to `hew_tcp_broadcast_except`.
