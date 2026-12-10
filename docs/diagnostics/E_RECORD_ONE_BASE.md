# E_RECORD_ONE_BASE

A record literal has more than one `..base`.

`..base` fills every field the literal does not name. With two bases, each
unnamed field would have two candidate values, so a literal takes one.

## Example

```hew,compile_fail
type Point { x: i64; y: i64; }

fn main() {
    let a = Point { x: 1, y: 2 };
    let b = Point { x: 3, y: 4 };
    let c = Point { ..a, ..b };
}
```

## How to fix

Use one base and name the fields that should come from elsewhere.

```hew
type Point { x: i64; y: i64; }

fn main() {
    let a = Point { x: 1, y: 2 };
    let b = Point { x: 3, y: 4 };
    let c = Point { y: b.y, ..a };
    println(c.x + c.y);
}
```
