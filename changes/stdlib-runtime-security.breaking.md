### Source changes

#### Standard library API

**`std.net.broadcast_except` has been removed.** It wrote synchronously to
every open TCP socket in the process across actor boundaries. Track
connections explicitly inside an owning actor (for example, a hub actor
holding a list of peer channels or actors) instead of broadcasting across
the process-global socket table.

### Behaviour changes

#### Standard library API

**`std.net.quic.new_client()` verifies server certificates by default.**
Client endpoints created by `quic.new_client()` now validate server
certificates against the bundled Mozilla root store instead of disabling TLS
verification. If you connect to a server using a private CA or a self-signed
development certificate (such as one paired with `quic.new_server_with_tls`),
pass the trusted CA PEM bundle explicitly:

```hew
let ep = quic.new_client_with_ca(ca_pem).expect("create QUIC client");
```

**`std.net.ipnet.is_private()` and `is_loopback()` classify IPv6 and
IPv4-mapped IPv6 ranges.** `is_private()` now returns `true` for IPv4
link-local (`169.254.0.0/16`), IPv6 unique local (`fc00::/7`), IPv6 link-local
(`fe80::/10`), and IPv4-mapped IPv6 (`::ffff:0:0/96`) addresses wrapping a
private IPv4 address. `is_loopback()` now returns `true` for IPv4-mapped IPv6
loopback addresses such as `::ffff:127.0.0.1`.

### Native, ABI and wire changes

**`hew_tcp_broadcast_except` has been removed from the C ABI.** Native callers
must remove any direct binding to `hew_tcp_broadcast_except`.
