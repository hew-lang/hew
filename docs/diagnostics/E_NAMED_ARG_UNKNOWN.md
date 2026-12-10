# E_NAMED_ARG_UNKNOWN

A named argument does not match any parameter of the function.

A named argument must use the name of a parameter of the function being called.
This is often a misspelling or a parameter that was renamed.

## Example

```hew,compile_fail
fn sub(a: i64, b: i64) -> i64 { a - b }

fn main() {
    println(sub(c: 1, b: 2));
}
```

## How to fix

Use the parameter's name as declared, or pass the argument by position.

```hew
fn sub(a: i64, b: i64) -> i64 { a - b }

fn main() {
    println(sub(a: 1, b: 2));
    println(sub(b: 2, a: 1));
    println(sub(5, 3));
}
```
