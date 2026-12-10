# E_SUPERVISOR_POOL_COUNT_MISSING

A supervisor `pool` has no `count:`.

A `pool` declares a fixed number of identical workers, so it states how many
with `count:`.

## Example

```hew,compile_fail
actor Worker {
    let id: i64;
    receive fn work(value: i64) -> i64 { value + id }
}

supervisor Farm {
    strategy: simple_one_for_one;
    pool workers: Worker { id: 7 };
}

fn main() {}
```

## How to fix

Add `count:` with the number of workers.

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
