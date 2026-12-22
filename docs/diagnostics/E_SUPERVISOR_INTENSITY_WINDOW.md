# E_SUPERVISOR_INTENSITY_WINDOW

A supervisor's restart window must be positive.

In `intensity: N within D`, `D` is the window over which restarts are counted.
It must be a `duration` expression greater than zero, such as `250ms` or `5m`.

## Example

```hew,compile_fail
actor Worker {
    let id: i64;
    receive fn work(value: i64) -> i64 { value + id }
}

supervisor Service {
    strategy: one_for_one;
    intensity: 5 within 0s;
    child worker: Worker { id: 1 };
}

fn main() {}
```

## How to fix

Use a positive duration.

```hew
actor Worker {
    let id: i64;
    receive fn work(value: i64) -> i64 { value + id }
}

supervisor Service {
    strategy: one_for_one;
    intensity: 5 within 250ms;
    child first: Worker { id: 1 };
    child second: Worker { id: 2 };
}

fn main() {
    let service = spawn Service;
    println(service.first.work(10).expect("work"));
    println(service.second.work(10).expect("work"));
}
```
