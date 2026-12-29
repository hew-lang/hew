# E_SUPERVISOR_WIRED_TO_TYPE_MISMATCH

A `wired_to:` entry does not match the child's fields or `init` parameters.

Each key in `wired_to: { key: sibling }` is a field that the child's spawn sets
or a parameter of its `init`, and the sibling's handle must have that key's
type.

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
    child front: Front wired_to: { source: store };
    child store: Store;
}

fn main() {}
```

## How to fix

Use the name of the field or `init` parameter, and wire a sibling of the matching actor type.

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
