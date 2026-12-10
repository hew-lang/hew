# E_RANGE_BOUND_TYPES

A range's bounds are not integers of one type.

Ranges such as `0..n` and `a..=b` step through integers, so both bounds must be
integers of the same type.

## Example

```hew,compile_fail
fn main() {
    let limit: f64 = 3.0;
    for i in 0..limit {
        println(i);
    }
}
```

## How to fix

Convert the bounds to one integer type.

```hew
fn main() {
    let limit: f64 = 3.0;
    for i in 0..(limit as i64) {
        println(i);
    }
}
```
