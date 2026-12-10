# E_SPAWN_ARG_UNKNOWN

A `spawn` names something that is neither a field of the actor nor a parameter
of its `init`.

`spawn Actor { name: value }` sets the actor's fields, or passes the parameters
of its `init` when it declares one. This is often a misspelling, or a field set
by `init` that the spawn tries to set directly.

## Example

```hew,compile_fail
actor Pair {
    let a: i64;
    let b: i64;
}

fn main() {
    let pair = spawn Pair { a: 1, b: 2, c: 3 };
}
```

## How to fix

Use the names the actor declares.

```hew
actor Pair {
    let a: i64;
    let b: i64;
    receive fn sum() -> i64 { a + b }
}

fn main() {
    let pair = spawn Pair { a: 1, b: 2 };
    println(pair.sum().expect("sum"));
}
```
