### Source changes

**Constants refuse a shift or remainder that would trap.** A constant such as
`const A: i8 = 1 >> 9;` was `0`, and `const B: i8 = -128 % -1;` was `0`, where
the running program traps. Both are now `E_CONST_INITIALIZER`. Shift by less
than the operand's width, and write the value you want.

### Behaviour changes

**Constants that mix integer widths compute each operation at its own width.**
With `const SMALL: u8 = 1;` and `const BIG: u32 = 0;`, the constant
`~SMALL | BIG` was `4294967294` and is now `254`, as in a function. Widen the
operand first, as in `const WIDE: u32 = 1;`, for the old value.
