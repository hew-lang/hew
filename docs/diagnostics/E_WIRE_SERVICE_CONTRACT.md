# E_WIRE_SERVICE_CONTRACT

A service contract names two payload types alike or does not fit a peer offer.

At `Node.publish`, `Node.lookup`, `peer.export(actor)` or
`peer.receive_service<Interface>()`, the compiler checks the complete binary
descriptor for the concrete type. It includes the operation declarations and
the reachable request, reply and failure schemas.

A contract names each payload type by its declared name, without its module,
so a client can declare its own copy of the type. A contract that reaches two
types with one name, such as `orders.Event` and `audit.Event`, is refused.
Otherwise adding the second type would change the name an existing client
expects for the first.

The descriptor may list up to 256 operations and use up to 65,408 bytes. The
rest of the 64 KiB offer carries the grant, address and authenticated session.

## How to fix

Give the payload types distinct declaration names, such as `AuditEvent`.

A type from a dependency cannot be renamed. Declare a `#[wire]` type of your
own with the same fields, such as `AuditEvent`, and convert to and from the
dependency's type where it is used, such as in the handler. A record that only holds the dependency's
type as a field still reaches it, so it does not resolve the clash.

For an oversized descriptor, expose a smaller interface. Split unrelated
operations among services or move shared wire fields into a common record.
The descriptor stores a shared record once. Local calls and ordinary codecs
need no peer offer.
