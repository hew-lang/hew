# E_OR_PATTERN_BINDINGS

The alternatives of an or-pattern bind different names.

An arm such as `.Circle(n) | .Square(n) => n` runs the same body whichever
alternative matched, so every alternative must bind the same names, with the
same types.

## Example

```hew,compile_fail
enum Shape { Circle(i64); Square(i64); Point; }

fn size(shape: Shape) -> i64 {
    match shape {
        .Circle(n) | .Point => n,
        .Square(n) => n,
    }
}

fn main() {
    println(size(Shape.Point));
}
```

## How to fix

Split the alternatives that bind different names into their own arms.

```hew
enum Shape { Circle(i64); Square(i64); Point; }

fn size(shape: Shape) -> i64 {
    match shape {
        .Circle(n) | .Square(n) => n,
        .Point => 0,
    }
}

fn main() {
    println(size(Shape.Point));
}
```
