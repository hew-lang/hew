# E_UNDEFINED_FIELD

A field was read, written or named in a pattern, but the type has no field by
that name.

Fields are the ones listed in the type's declaration. Tuples have no named
fields; their elements are read by position, as `.0`, `.1` and so on. When a
close spelling exists, the error suggests it.

## Example

```hew,compile_fail
type Point { x: i64; y: i64; }

fn main() {
    let point = Point { x: 1, y: 2 };
    println(point.z);
}
```

## How to fix

Use a field the type declares, or add the field to the type.

```hew
type Point { x: i64; y: i64; }

fn main() {
    let point = Point { x: 1, y: 2 };
    println(point.y);
}
```
