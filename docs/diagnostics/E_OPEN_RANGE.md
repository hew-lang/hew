# E_OPEN_RANGE

A range with a missing bound appears outside a slice.

A slice takes its missing start or end from the value being sliced.
A standalone range needs both bounds.

## Example

```hew,compile_fail
fn main() {
    let prefix = ..2;
}
```

## How to fix

Put the open range inside brackets on a vector, string or byte buffer.
For a standalone range, write both bounds, as in `0..2`.

```hew
fn main() {
    let values: Vec<i64> = [1, 2, 3];
    let prefix = values[..2];
    println(prefix.len());
}
```
