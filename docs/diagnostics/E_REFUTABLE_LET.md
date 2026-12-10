# E_REFUTABLE_LET

A plain `let` uses a pattern that might not match.

A pattern like `.Some(n)` matches only some values. A plain `let` has no path
for a value that does not match, so it accepts only patterns that always match,
such as names, tuples and records.

## Example

```hew,compile_fail
fn main() {
    let value: Option<i64> = .Some(3);
    let .Some(n) = value;
    println(n);
}
```

## How to fix

Add an `else` block that leaves (`return`, `break`, `continue` or `panic`), or
use `if let` or `match`.

```hew
fn main() {
    let value: Option<i64> = .Some(3);
    let .Some(n) = value else {
        return;
    };
    println(n);
    if let .Some(m) = value {
        println(m);
    }
}
```
