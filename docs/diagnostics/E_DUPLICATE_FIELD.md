# E_DUPLICATE_FIELD

A record literal or record pattern names the same field more than once.

Each field gets exactly one value in a literal and one subpattern in a
pattern. A repeated name is usually a typo for another field.

## Example

```hew,compile_fail
type Point { x: i64; y: i64; }

fn main() {
    let point = Point { x: 1, x: 2 };
    println(point.x);
}
```

## How to fix

Name each field once.

```hew
type Point { x: i64; y: i64; }

fn main() {
    let point = Point { x: 1, y: 2 };
    println(point.x);
}
```
