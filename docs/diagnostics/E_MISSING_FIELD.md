# E_MISSING_FIELD

A record or struct-variant literal leaves out a field its type declares.

Every field needs a value when the value is built; Hew has no implicit
defaults for fields. The message names the first field that is missing.

## Example

```hew,compile_fail
type Point { x: i64; y: i64; }

fn main() {
    let point = Point { x: 1 };
    println(point.x);
}
```

## How to fix

Give every declared field a value, or copy the rest from an existing value
with `..base`.

```hew
type Point { x: i64; y: i64; }

fn main() {
    let origin = Point { x: 0, y: 0 };
    let point = Point { x: 1, ..origin };
    println(point.y);
}
```
