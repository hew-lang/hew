# E_BINARY_OPERAND_TYPES

An operator was applied to operands of types it does not accept together.

Arithmetic, comparison and bitwise operators need operands of matching types:
two integers of the same width, two `bool`s for `&`, `|` and `^`, and so on.
Hew does not convert between them implicitly.

## Example

```hew,compile_fail
fn main() {
    let flags = true & 1;
}
```

## How to fix

Make both operands the same type, converting one explicitly if needed.

```hew
fn main() {
    let flags = true & (1 == 1);
    println(flags);
}
```
