# E_SUPERVISOR_SET_SIZE_TYPE

A children set size needs an integer.

The `count:` and `max:` clauses accept integer expressions, including
expressions over the supervisor’s parameters.

## Example

```hew,compile_fail
actor Worker {
    let id: i64;
    receive fn read() -> i64 { id }
}

supervisor Farm {
    children workers: Worker max: "3";
}

fn main() {}
```

## How to fix

Write an integer expression.

```hew
actor Worker {
    let id: i64;
    receive fn read() -> i64 { id }
}

supervisor Farm {
    children workers: Worker max: 3;
}

fn main() {}
```
