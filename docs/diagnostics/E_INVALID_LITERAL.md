# E_INVALID_LITERAL

A literal value is malformed.

Integer, float, character and string literals have fixed forms. A
hexadecimal literal needs at least one digit after `0x`, a character literal
holds one character, a string must be closed on the line it opens, and an
exponent needs a fractional part (`1.0e3`). The message says what is wrong.

## Example

```hew,compile_fail
fn main() {
    let mask = 0x;
}
```

## How to fix

Write the literal in its complete form.

```hew
fn main() {
    let mask = 0xff;
    println(mask);
}
```
