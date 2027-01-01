### Source changes

**Constants refuse an operation that would trap.** `const A: i8 = 1 >> 9;` and
`const B: i8 = -128 % -1;` were `0`, and with `const LOW: i8 = -128;` and
`const ONE: i32 = 1;`, `-LOW + ONE` was `129`. The running program traps in all
three, and now each is `E_CONST_INITIALIZER`. Shift by less than the operand's
width, widen the operand first, or write the value you want.

### Behaviour changes

**Constants that mix integer widths compute each operation at its own width.**
With `const SMALL: u8 = 1;` and `const BIG: u32 = 0;`, the constant
`~SMALL | BIG` was `4294967294` and is now `254`, as in a function. Widen the
operand first, as in `const WIDE: u32 = 1;`, for the old value.
