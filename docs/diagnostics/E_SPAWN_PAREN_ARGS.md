# E_SPAWN_PAREN_ARGS

`spawn` passed an actor's state in parentheses.

An actor's state fields are named, so `spawn` sets them in braces: `spawn Pair
{ a: 1, b: 2 }`. The parenthesized form read like positional arguments but
bound by name, which hid mistakes like swapped fields.

## Example

```hew,compile_fail
actor Pair { let a: i64; let b: i64; }

fn main() {
    let a = 1;
    let b = 2;
    let pair = spawn Pair(b, a);
}
```

## How to fix

Write the fields in braces.

```hew
actor Pair { let a: i64; let b: i64; }

fn main() {
    let a = 1;
    let b = 2;
    let pair = spawn Pair { a, b };
    stop(pair);
    stopped(pair);
}
```
