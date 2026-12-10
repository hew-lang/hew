# E_CONST_INITIALIZER

A constant's initializer cannot be evaluated at compile time.

Constants are computed while compiling. The initializer must use only literals,
other constants and operators the compiler can evaluate, and its result must
fit the declared type. Arithmetic that overflows the type is refused rather
than wrapped.

## Example

```hew,compile_fail
const LIMIT: i8 = 127;
const NEXT: i8 = LIMIT + 1;

fn main() { println(NEXT); }
```

## How to fix

Declare the constant with a type wide enough for the value, or change the value
so it fits.

```hew
const LIMIT: i16 = 127;
const NEXT: i16 = LIMIT + 1;

fn main() {
    println(NEXT);
}
```
