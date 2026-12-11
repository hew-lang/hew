# E_EXPECTED_PATTERN

A pattern was required, but the code at that position cannot start one.

`match` arms, `let` bindings and `for` loops begin with a pattern: a name, a
literal, `_`, a variant such as `.Some(x)`, a tuple, a record or a range.

## Example

```hew,compile_fail
fn main() {
    match 1 {
        + => println("plus"),
    }
}
```

## How to fix

Start the arm with a pattern.

```hew
fn main() {
    match 1 {
        1 => println("one"),
        _ => println("other"),
    }
}
```
