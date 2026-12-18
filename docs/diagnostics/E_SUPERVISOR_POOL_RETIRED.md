# E_SUPERVISOR_POOL_RETIRED

The `pool` declaration and `simple_one_for_one` strategy have been retired.

A `children` set works under any restart strategy. Its members default to
`temporary`. An individual crash affects only the member that crashed.

## Example

```hew,compile_fail
actor Worker {
    let id: i64;
    receive fn read() -> i64 { id }
}

supervisor Farm {
    strategy: simple_one_for_one;
    pool workers: Worker { id: 7 } count: 4;
}

fn main() {}
```

## How to fix

Use `children` and choose `restart: permanent` to keep replacing workers.
To obtain an individual handle, start a member with `spawn farm.workers { id: 8 }`.

```hew
actor Worker {
    let id: i64;
    receive fn read() -> i64 { id }
}

supervisor Farm {
    strategy: one_for_one;
    children workers: Worker { id: 7 } count: 4 restart: permanent;
}

fn main() {}
```
