# E_SUPERVISOR_POOL_COUNT_NON_POSITIVE

A supervisor `pool` has a `count:` of zero or less.

A pool must hold at least one worker.

## Example

```hew,compile_fail
actor Worker {
    let id: i64;
    receive fn work(value: i64) -> i64 { value + id }
}

supervisor Farm {
    strategy: simple_one_for_one;
    pool workers: Worker { id: 7 } count: 0;
}

fn main() {}
```

## How to fix

Use a positive count.

```hew
actor Worker {
    let id: i64;
    receive fn work(value: i64) -> i64 { value + id }
}

supervisor Farm {
    strategy: simple_one_for_one;
    intensity: 3 within 60s;
    pool workers: Worker { id: 7 } count: 4;
}

fn main() {
    let farm = spawn Farm;
    println(farm.workers.len());
}
```
