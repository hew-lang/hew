# E_PATTERN_MISSING_FIELDS

A record pattern leaves out fields and does not end with `..`.

A record pattern must account for every field, so that adding a field to the
type makes you revisit the code that takes it apart. End the pattern with `..`
to say that the other fields are ignored on purpose.

## Example

```hew,compile_fail
type Point { x: i64; y: i64; }

fn main() {
    let point = Point { x: 1, y: 2 };
    match point {
        Point { x } => println(x),
    }
}
```

## How to fix

Name the missing fields, or end the pattern with `..`.

```hew
type Point { x: i64; y: i64; }

fn main() {
    let point = Point { x: 1, y: 2 };
    match point {
        Point { x, .. } => println(x),
    }
}
```
