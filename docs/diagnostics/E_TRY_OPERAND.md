# E_TRY_OPERAND

`?` or `handle` is applied to a value that is not a `Result` or `Option`.

`?` passes on the error of a failing call, a `Result` or the `None` of an
`Option`, and `handle` deals with a `Result`'s error. Any other value has
nothing to propagate.

## Example

```hew,compile_fail
fn half(n: i64) -> i64 fails string {
    let value = n?;
    value / 2
}

fn main() {
    match half(8) {
        .Ok(v) => println(v),
        .Err(e) => println(e),
    }
}
```

## How to fix

Apply `?` to a call or value that can fail, or use the value directly.

```hew
fn parse_even(n: i64) -> i64 fails string {
    if n % 2 != 0 {
        return error "odd";
    }
    n
}

fn half(n: i64) -> i64 fails string {
    let value = parse_even(n)?;
    value / 2
}

fn main() {
    match half(8) {
        .Ok(v) => println(v),
        .Err(e) => println(e),
    }
}
```
