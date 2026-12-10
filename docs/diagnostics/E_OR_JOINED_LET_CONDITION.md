# E_OR_JOINED_LET_CONDITION

A `let` pattern in a condition was joined with `||`.

`if let pattern = value` binds names that the body can use. With `||`, the body
could run when the pattern did not match, and the names would have no value.
Conditions can join `let` patterns with `&&` only.

## Example

```hew,compile_fail
fn main() {
    let value: Option<i64> = .Some(1);
    if let .Some(n) = value || true { println(n); }
}
```

## How to fix

Use `match`, or test the alternatives in separate branches.

```hew
fn main() {
    let value: Option<i64> = .Some(1);
    match value {
        .Some(n) => println(n),
        .None => println("none"),
    }
}
```
