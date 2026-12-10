# E_OPTIONAL_CHAIN_RESULT

`?.` was used on a `Result`.

`?.` reads through an `Option` and keeps the absence. A `Result` carries an
error, which `?.` would lose, so it is not accepted.

## Example

```hew,compile_fail
fn parse(text: string) -> Result<string, string> {
    .Ok(text)
}

fn main() {
    println(parse("hew")?.len());
}
```

## How to fix

Propagate the error first with `(value?).member` in a function that `fails`, or
recover it with `match` or `handle`.

```hew
fn parse(text: string) -> Result<string, string> {
    .Ok(text)
}

fn length(text: string) -> i64 fails string {
    (parse(text)?).len()
}

fn main() {
    println(length("hew").expect("parse"));
}
```
