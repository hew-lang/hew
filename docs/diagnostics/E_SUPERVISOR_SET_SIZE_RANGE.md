# E_SUPERVISOR_SET_SIZE_RANGE

A children set size is out of range or the initial count exceeds the maximum.

Both `count:` and `max:` take values from 1 through 2147483647. Without
`max:`, the set has no count limit. The supervisor checks dynamic sizes
during construction.

## Example

```hew,compile_fail
actor Worker {
    let id: i64;
    receive fn read() -> i64 { id }
}

supervisor Farm {
    children workers: Worker { id: 7 } count: 4 max: 3;
}

fn main() {}
```

## How to fix

Choose a maximum at least as large as the count. Omit the key template
and the count to start with zero members.

```hew
actor Worker {
    let id: i64;
    receive fn read() -> i64 { id }
}

supervisor Farm {
    children workers: Worker { id: 7 } count: 4 max: 6;
}

fn main() {}
```
