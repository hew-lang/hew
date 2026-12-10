# E_SUPERVISOR_POOL_COUNT_TYPE

A supervisor `pool` has a `count:` that is not an integer.

`count:` is the number of workers in the pool, written as an integer.

## Example

```hew,compile_fail
actor Worker {
    let id: i64;
    receive fn work(value: i64) -> i64 { value + id }
}

supervisor Farm {
    strategy: simple_one_for_one;
    pool workers: Worker { id: 7 } count: "four";
}

fn main() {}
```

## How to fix

Write the count as an integer.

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
