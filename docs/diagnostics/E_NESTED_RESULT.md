# E_NESTED_RESULT

A failing closure would wrap its result in another `Result` with the same error.

The first `?` on a `Result` tells Hew that the closure can fail. Hew wraps
the success value in `.Ok`. Returning a second fallible call directly would
put that call's entire `Result` inside `.Ok`.

## Example

```hew,compile_fail
fn check(n: i64) -> i64 fails string {
    if n < 0 { return error "negative"; }
    n
}

fn main() {
    let next = |n: i64| {
        let value = check(n)?;
        check(value + 1)
    };
    let _ = next(2);
}
```

## How to fix

Apply `?` to the second call too. If both layers are intentional, declare
the closure's success type and its `fails` clause explicitly.

```hew
fn check(n: i64) -> i64 fails string {
    if n < 0 { return error "negative"; }
    n
}

fn main() {
    let next = |n: i64| {
        let value = check(n)?;
        check(value + 1)?
    };
    println(next(2).expect("positive"));
}
```
