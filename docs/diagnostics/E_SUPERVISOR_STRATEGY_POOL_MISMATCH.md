# E_SUPERVISOR_STRATEGY_POOL_MISMATCH

A supervisor's strategy does not fit its children.

`simple_one_for_one` supervises exactly one `pool` of identical workers. The
other strategies (`one_for_one`, `one_for_all`, `rest_for_one`) supervise named
`child` entries and cannot hold a pool.

## Example

```hew,compile_fail
actor Worker {
    let id: i64;
    receive fn work(value: i64) -> i64 { value + id }
}

supervisor Farm {
    strategy: one_for_one;
    pool workers: Worker { id: 7 } count: 4;
}

fn main() {}
```

## How to fix

Use `simple_one_for_one` with a single `pool`, or another strategy with named
`child` entries.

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
