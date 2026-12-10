# E_SUPERVISOR_INTENSITY_RESTARTS

A supervisor's restart budget is out of range.

`intensity: N within D` allows at most `N` restarts in any window of length
`D`. `N` must be a whole number from 0 to 4294967295.

## Example

```hew,compile_fail
actor Worker {
    let id: i64;
    receive fn work(value: i64) -> i64 { value + id }
}

supervisor Service {
    strategy: one_for_one;
    intensity: 5000000000 within 10s;
    child worker: Worker { id: 1 };
}

fn main() {}
```

## How to fix

Use a restart count in range. Small budgets, such as 3 to 10, are typical.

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
