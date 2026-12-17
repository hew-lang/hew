# E_DIVISION_BY_ZERO

An integer or duration division or remainder uses a compile-time zero divisor.

Dividing or taking a remainder by zero traps at run time for integers and
durations. When the divisor is a constant expression that evaluates to zero,
the compiler refuses the expression instead of waiting for a run-time fault.
Floating-point division by `0.0` is unaffected and follows IEEE 754 semantics.

## Example

```hew,compile_fail
fn main() {
    let x = 10;
    println(x / 0);
}
```

## How to fix

Use a non-zero divisor, or guard a run-time divisor before dividing.

```hew
fn safe_div(a: i64, b: i64) -> Option<i64> {
    if b == 0 {
        .None
    } else {
        .Some(a / b)
    }
}

fn main() {
    match safe_div(10, 2) {
        .Some(q) => println(q),
        .None => println("cannot divide by zero"),
    }
}
```
