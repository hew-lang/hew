# E_LET_ELSE_FALLTHROUGH

The `else` block of a `let ... else` can finish normally.

`let pattern = value else { ... }` binds the pattern's names for the rest of
the block. When the pattern does not match, there is nothing to bind, so the
`else` block must leave: `return`, `break`, `continue`, or a call that never
returns, such as `panic`.

## Example

```hew,compile_fail
fn describe(value: Option<i64>) -> i64 {
    let .Some(n) = value else {
        println("no value");
    };
    n * 2
}

fn main() {
    println(describe(.Some(2)));
}
```

## How to fix

End the `else` block with `return`, `break`, `continue` or `panic`.

```hew
fn describe(value: Option<i64>) -> i64 {
    let .Some(n) = value else {
        println("no value");
        return 0;
    };
    n * 2
}

fn main() {
    println(describe(.Some(2)));
    println(describe(.None));
}
```
