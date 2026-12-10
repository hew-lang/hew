# E_SUPERVISOR_SELF_SUPERVISION

A supervisor lists itself as one of its children.

A supervisor starts its children when it starts, so supervising itself would
start copies without end.

## Example

```hew,compile_fail
supervisor Service {
    strategy: one_for_one;
    child again: Service;
}

fn main() {}
```

## How to fix

List only other actors and supervisors as children.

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
