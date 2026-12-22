# E_SUPERVISOR_SET_TEMPLATE

A children set with a key template needs a `count:` clause.

The keys in braces supply each initial member. The `count:` clause outside
the braces states how many members to start.

## Example

```hew,compile_fail
actor Worker {
    let id: i64;
    receive fn read() -> i64 { id }
}

supervisor Farm {
    children workers: Worker { id: 7 };
}

fn main() {}
```

## How to fix

Add a count. For a worker without keys, write `children workers: Worker count: 4;`.
To start empty, omit both the template and the count.

```hew
actor Worker {
    let id: i64;
    receive fn read() -> i64 { id }
}

supervisor Farm {
    children workers: Worker { id: 7 } count: 4;
}

fn main() {}
```
