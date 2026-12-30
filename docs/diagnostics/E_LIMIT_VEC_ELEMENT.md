# E_LIMIT_VEC_ELEMENT

The compiler cannot index or slice a vector of this element type.

The vector itself can be valid even when the compiler cannot read its elements
this way. For example, one closure can be read from a vector by its index, but
a range of closures cannot be copied into a new vector.

## Example

```hew,compile_fail
fn main() {
    let steps = [|x: i64| x + 1];
    let first = steps[0..1];
    println(first.len());
}
```

## How to fix

Read the elements you need one at a time.

```hew,no_run
fn main() {
    let steps = [|x: i64| x + 1];
    let first = steps[0];
    println(first(1));
}
```
