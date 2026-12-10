# E_CLOSURE_SHAPE_MISMATCH

A closure was assigned where a closure of a different shape was expected.

A closure variable has a callable type fixed by its first value: the number and
types of its parameters and its return type. A later assignment must have the
same shape.

## Example

```hew,compile_fail
fn main() {
    var transform = |v: i64| v * 2;
    transform = |v: i64, w: i64| v + w;
}
```

## How to fix

Assign a closure with the same parameters and return type, or keep a closure
with a different shape in its own variable.

```hew
fn main() {
    var transform = |v: i64| v * 2;
    transform = |v: i64| v + 10;
    let combine = |v: i64, w: i64| v + w;
    println(transform(1));
    println(combine(1, 2));
}
```
