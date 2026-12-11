# E_EXPECTED_EXPRESSION

A value was required, but the code at that position cannot start one.

After `=`, an operator, `return`, or an opening parenthesis, the parser needs
an expression. The message names what it found instead.

## Example

```hew,compile_fail
fn main() {
    let total = ;
}
```

## How to fix

Write the missing value.

```hew
fn main() {
    let total = 0;
    println(total);
}
```
