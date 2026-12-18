# E_WIRE_SERVICE_CONTRACT

A service contract cannot be encoded within the size of a peer offer.

At `peer.export(actor)` or `peer.receive_service<Interface>()`, the compiler
checks the complete binary descriptor for the concrete type. It includes
the operation declarations and the reachable request, reply and failure
schemas. The descriptor may list up to 256 operations and use up to 65,408 bytes. The rest of the 64 KiB
offer carries the grant, address and authenticated session.

## How to fix

Expose a smaller interface. Split unrelated operations among services or
move shared wire fields into a common record. The descriptor stores a
shared record once. Local calls and ordinary codecs need no peer offer.
