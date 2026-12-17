# E_SHIFT_OVERFLOW

A bitwise shift uses a constant shift count outside `0..bit_width` of the left operand.

Shifting an integer left or right by a negative count or by at least its bit
width traps at run time. When the shift count is a compile-time constant outside
the valid range for the left operand's type (for example `0..8` for `u8`,
`0..32` for `i32`, or `0..64` for `i64`), the compiler rejects the expression.

## Example

```hew,compile_fail
fn main() {
    let x: i32 = 1;
    println(x << 32);
}
```

## How to fix

Keep the shift count strictly less than the bit width of the left operand, or
widen the left operand before shifting.

```hew
fn main() {
    let x: i64 = 1;
    println(x << 32);
}
```
