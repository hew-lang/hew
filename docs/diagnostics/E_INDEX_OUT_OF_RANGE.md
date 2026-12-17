# E_INDEX_OUT_OF_RANGE

A constant index is negative or outside the bounds of a fixed-size array.

When an array has a fixed size such as `[i64; 3]` and the index is a constant
expression (literal, arithmetic or `const` binding), the compiler checks the
index against the array length before the program runs. Negative constant
indices on `Vec`, `string`, `bytes`, slices and arrays are likewise refused at
compile time.

## Example

```hew,compile_fail
fn main() {
    let counts: [i64; 3] = [1, 2, 3];
    println(counts[5]);
}
```

## How to fix

Use an index inside the array's bounds.

```hew
fn main() {
    let counts: [i64; 3] = [1, 2, 3];
    println(counts[2]);
}
```
