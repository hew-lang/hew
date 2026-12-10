# E_SPAWN_ARG_DUPLICATE

A `spawn` gave the same field twice.

Each field of the actor, or parameter of its `init`, gets exactly one value.

## Example

```hew,compile_fail
actor Pair {
    let a: i64;
    let b: i64;
}

fn main() {
    let pair = spawn Pair { a: 1, a: 2, b: 3 };
}
```

## How to fix

Give each field once.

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
