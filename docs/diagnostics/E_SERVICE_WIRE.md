# E_SERVICE_WIRE

A peer service is missing wire handlers.

A peer can call only handlers exposed over the wire. Exporting an actor
requires at least one such handler. Receiving a service requires every
handler in the requested type to be available to the peer.

## Example

```hew,compile_fail
import std.net;

actor Counter {
    receive fn read() -> i64 { 1 }
}

fn acquire(peer: net.PeerSession) {
    let _ = peer.receive_service<Counter>();
}

fn main() {}
```

## How to fix

Mark the public handlers with `#[wire]`. If some handlers must stay
local, request the published interface that exposes just the remote
operations.

```hew
import std.net;

actor Counter {
    #[wire]
    receive fn read() -> i64 { 1 }
}

fn acquire(peer: net.PeerSession) {
    let _ = peer.receive_service<Counter>();
}

fn main() {}
```
