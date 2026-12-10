# E_SUPERVISOR_DUPLICATE_CHILD

A supervisor declares two children with the same name.

Each child is reached by name, as in `service.worker`, so names must be unique
within a supervisor.

## Example

```hew,compile_fail
actor Worker {
    let id: i64;
    receive fn work(value: i64) -> i64 { value + id }
}

supervisor Service {
    strategy: one_for_one;
    child worker: Worker { id: 1 };
    child worker: Worker { id: 2 };
}

fn main() {}
```

## How to fix

Give each child its own name. For several identical workers, use a `pool` under
a `simple_one_for_one` supervisor.

```hew
actor Worker {
    let id: i64;
    receive fn work(value: i64) -> i64 { value + id }
}

supervisor Service {
    strategy: one_for_one;
    intensity: 5 within 10s;
    child first: Worker { id: 1 };
    child second: Worker { id: 2 };
}

fn main() {
    let service = spawn Service;
    println(service.first.work(10).expect("work"));
    println(service.second.work(10).expect("work"));
}
```
