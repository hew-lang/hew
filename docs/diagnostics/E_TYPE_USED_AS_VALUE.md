# E_TYPE_USED_AS_VALUE

A type name was used where a value is expected.

A type such as `Point` describes values; it is not one. To make a value, call a
constructor or write a record literal.

## Example

```hew,compile_fail
type Point { x: i64; y: i64; }

fn main() {
    let p = Point;
}
```

## How to fix

Build a value of the type.

```hew
type Point { x: i64; y: i64; }

fn main() {
    let p = Point { x: 1, y: 2 };
    println(p.x + p.y);
}
```
