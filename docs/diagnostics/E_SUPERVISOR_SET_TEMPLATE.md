# E_SUPERVISOR_SET_TEMPLATE

A children set needs its key template and `count:` together.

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

Add a count. Use `{} count: 4` when the actor needs no keys.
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
