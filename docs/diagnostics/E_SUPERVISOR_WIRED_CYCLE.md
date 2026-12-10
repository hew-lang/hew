# E_SUPERVISOR_WIRED_CYCLE

Children of a supervisor are wired to each other in a loop.

A child wired to a sibling starts after that sibling, so that it can receive
the sibling's handle. If two children each need the other, neither can start
first.

## Example

```hew,compile_fail
actor Ping {
    let peer: Pong;
    init(other: Pong) { self.peer = other; }
}

actor Pong {
    let peer: Ping;
    init(other: Ping) { self.peer = other; }
}

supervisor Pair {
    strategy: one_for_one;
    child ping: Ping wired_to: { other: pong };
    child pong: Pong wired_to: { other: ping };
}

fn main() {}
```

## How to fix

Wire in one direction only. If the other direction is needed, pass the handle
later in a message.

```hew
actor Store {
    receive fn get() -> i64 { 7 }
}

actor Front {
    let store: Store;
    init(upstream: Store) { self.store = upstream; }
    receive fn read() -> i64 { store.get().expect("get") }
}

supervisor Service {
    strategy: one_for_one;
    child front: Front wired_to: { upstream: store };
    child store: Store;
}

fn main() {
    let service = spawn Service;
    println(service.front.read().expect("read"));
}
```
