# E_SUPERVISOR_WIRED_TO_UNKNOWN_SIBLING

A `wired_to:` entry names a child the supervisor does not declare.

`wired_to: { param: sibling }` passes the handle of another child of the same
supervisor to this child's `init`. The sibling must be a `child` of this
supervisor.

## Example

```hew,compile_fail
actor Store {
    receive fn get() -> i64 { 7 }
}

actor Front {
    let store: Store;
    init(upstream: Store) { self.store = upstream; }
}

supervisor Service {
    strategy: one_for_one;
    child front: Front wired_to: { upstream: cache };
    child store: Store;
}

fn main() {}
```

## How to fix

Name a declared child, or declare the missing one.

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
