# E_NOT_ITERABLE

A `for` loop runs over a value that cannot be iterated.

`for` takes ranges, arrays, `Vec`, maps, sets, generators, streams and
types that implement `IntoIterator`. A single value such as a number or a
`bool` is not a sequence.

## Example

```hew,compile_fail
fn main() {
    let total = 3;
    for n in total {
        println(n);
    }
}
```

## How to fix

Loop over a range or a collection.

```hew
fn main() {
    let total = 3;
    for n in 0..total {
        println(n);
    }
}
```
