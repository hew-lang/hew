# E_ARRAY_LENGTH

A fixed-size array was given a different number of elements than its type
declares.

The length is part of an array's type: `[i64; 3]` holds exactly three
values. A literal must list that many, and a repeat literal `[value; count]`
must use that count, written as a constant.

## Example

```hew,compile_fail
fn main() {
    let rgb: [i64; 3] = [255, 128];
    println(rgb[0]);
}
```

## How to fix

Give the array as many elements as its type declares, or change the declared
length.

```hew
fn main() {
    let rgb: [i64; 3] = [255, 128, 0];
    println(rgb[0]);
}
```
