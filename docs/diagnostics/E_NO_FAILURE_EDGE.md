# E_NO_FAILURE_EDGE

`return error` or `?` was used in a function that does not declare `fails`.

A function that can fail says so in its signature: `-> T fails E`. Callers then
see a `Result<T, E>`. `return error e` and `?` leave through that failure path,
so the function must declare it.

## Example

```hew,compile_fail
fn parse(text: string) -> i64 {
    if text.is_empty() {
        return error "empty";
    }
    1
}

fn main() {}
```

## How to fix

Add `fails E` to the signature. A function that returns `Result<T, E>`
explicitly builds its value with `.Ok(...)` and `.Err(...)` instead.

```hew
fn parse(text: string) -> i64 fails string {
    if text.is_empty() {
        return error "empty";
    }
    1
}

fn main() {
    match parse("") {
        .Ok(n) => println(n),
        .Err(e) => println(f"failed: {e}"),
    }
}
```
