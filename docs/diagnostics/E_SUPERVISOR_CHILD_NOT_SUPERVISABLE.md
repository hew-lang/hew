# E_SUPERVISOR_CHILD_NOT_SUPERVISABLE

A supervisor child names a type that is neither an actor nor a supervisor.

A supervisor starts, watches and restarts its children, so each `child` or
`pool` entry must name an actor or another supervisor.

## Example

```hew,compile_fail
type Config { id: i64; }

supervisor Service {
    strategy: one_for_one;
    child config: Config { id: 1 };
}

fn main() {}
```

## How to fix

Name an actor or supervisor. Pass plain data as the child actor's fields.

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
