# E_INVALID_OPERATOR

A unary operator is applied to a type that does not support it.

Unary operators work on specific types: `-` on signed numbers, `!` on `bool`
and `~` on integers. Hew does not convert between types implicitly.

## Example

```hew,compile_fail
fn main() {
    let flag = true;
    println(-flag);
}
```

## How to fix

Use an operator that fits the type, such as `!` for a `bool`.

```hew
fn main() {
    let flag = true;
    println(!flag);
}
```
