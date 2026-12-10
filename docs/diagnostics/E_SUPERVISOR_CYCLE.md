# E_SUPERVISOR_CYCLE

Supervisors supervise each other in a loop.

Supervision is a tree: each supervisor starts its children, and a child
supervisor starts its own. If `Outer` supervises `Inner` and `Inner` supervises
`Outer`, starting either would never finish.

## Example

```hew,compile_fail
actor Worker {
    let id: i64;
    receive fn work(value: i64) -> i64 { value + id }
}

supervisor Outer {
    strategy: one_for_one;
    child inner: Inner;
}

supervisor Inner {
    strategy: one_for_one;
    child outer: Outer;
}

fn main() {}
```

## How to fix

Arrange supervisors as a tree, with each supervisor below exactly one parent.

```hew
actor Worker {
    let id: i64;
    receive fn work(value: i64) -> i64 { value + id }
}

supervisor Team {
    strategy: one_for_one;
    child lead: Worker { id: 1 };
}

supervisor Service {
    strategy: one_for_one;
    child team: Team;
    child spare: Worker { id: 2 };
}

fn main() {
    let service = spawn Service;
    println(service.spare.work(10).expect("work"));
}
```
