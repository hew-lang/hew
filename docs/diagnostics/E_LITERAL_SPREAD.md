# E_LITERAL_SPREAD

A spread appears in a byte buffer or fixed-size array literal.

A vector's length is known at run time. A fixed-size array must have
exactly the number of elements its type declares.

## Example

```hew,compile_fail
fn main() {
    let tail: Vec<i64> = [2, 3];
    let numbers: [i64; 3] = [1, ..tail];
    println(numbers[0]);
}
```

## How to fix

Use a vector for a spread, or list every element of a fixed-size array.
For `bytes`, join buffers with `+`.

```hew
fn main() {
    let tail: Vec<i64> = [2, 3];
    let numbers: Vec<i64> = [1, ..tail];
    println(numbers[0]);
}
```
