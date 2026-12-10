# E_NAMED_ARG_MISSING

A call that uses named arguments left out a parameter.

Every parameter needs an argument. When a call names its arguments, the
compiler reports each parameter that has none.

## Example

```hew,compile_fail
fn sub(a: i64, b: i64) -> i64 { a - b }

fn main() {
    println(sub(b: 2));
}
```

## How to fix

Supply every parameter.

```hew
fn sub(a: i64, b: i64) -> i64 { a - b }

fn main() {
    println(sub(a: 1, b: 2));
    println(sub(b: 2, a: 1));
    println(sub(5, 3));
}
```
