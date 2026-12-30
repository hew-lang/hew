# E_OPTION_PROPAGATION

An `Option` has no way to propagate absence from this body.

On an `Option`, `?` returns `.None` from the enclosing function or closure
when the value is absent. That requires an `Option` return type. A closure
that already propagates errors cannot treat absence as one of those errors.

## Example

```hew,compile_fail
fn count(value: Option<i64>) -> i64 {
    value?
}

fn main() {
    println(count(.None));
}
```

## How to fix

Choose a fallback with `??`, handle both cases with `match`, or return an
`Option` from the function. In a failing closure, `ok_or` can turn absence
into an error of the expected type.

```hew
fn count(value: Option<i64>) -> i64 {
    value ?? 0
}

fn main() {
    println(count(.None));
}
```
