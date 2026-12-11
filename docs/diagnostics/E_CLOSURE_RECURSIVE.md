# E_CLOSURE_RECURSIVE

A closure refers to the binding it is being assigned to.

A closure captures values that exist when it is created, and its own binding
does not exist until the closure has been built. A closure therefore cannot
call itself through that name.

## Example

```hew,compile_fail
fn main() {
    let factorial = |n: i64| -> i64 {
        if n == 0 { 1 } else { n * factorial(n - 1) }
    };
    println(factorial(5));
}
```

## How to fix

Write a named function, which can call itself.

```hew
fn factorial(n: i64) -> i64 {
    if n == 0 { 1 } else { n * factorial(n - 1) }
}

fn main() {
    println(factorial(5));
}
```
