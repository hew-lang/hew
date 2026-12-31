### Behaviour changes

#### Standard library API

**`std.net.ipnet` refuses CIDRs whose address is not valid on its own.** The
`cidr_*` functions return `InvalidCidr` for an IPv4 octet with a leading zero,
such as `192.168.01.0/24`, and for an IPv6 address that writes all eight groups
and also `::`, such as `1:2:3:4::5:6:7:8/64`. Write `192.168.1.0/24` and
`1:2:3:4:5:6:7:8/64`.
