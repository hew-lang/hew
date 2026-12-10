# E_NAMED_ARG_DUPLICATE

A call passed the same parameter twice.

Each parameter takes exactly one argument, whether passed by position or by
name.

## Example

```hew,compile_fail
fn sub(a: i64, b: i64) -> i64 { a - b }

fn main() {
    println(sub(a: 1, a: 2));
}
```

## How to fix

Pass each parameter once.

```hew
fn sub(a: i64, b: i64) -> i64 { a - b }

fn main() {
    println(sub(a: 1, b: 2));
    println(sub(b: 2, a: 1));
    println(sub(5, 3));
}
```
