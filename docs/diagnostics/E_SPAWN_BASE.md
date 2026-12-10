# E_SPAWN_BASE

`spawn` was given a `..base` spread.

`..base` copies the fields of an existing value, but an actor handle has no
field values to copy, so every state field of a spawned actor is written out.

## Example

```hew,compile_fail
actor Pair { let a: i64; let b: i64; }

fn main() {
    let first = spawn Pair { a: 1, b: 2 };
    let other = spawn Pair { a: 3, ..first };
}
```

## How to fix

Name each field.

```hew
actor Pair { let a: i64; let b: i64; }

fn main() {
    let first = spawn Pair { a: 1, b: 2 };
    let other = spawn Pair { a: 3, b: 2 };
    stop(first);
    stop(other);
    stopped(first);
    stopped(other);
}
```
