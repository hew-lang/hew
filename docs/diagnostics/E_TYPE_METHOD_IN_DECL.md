# E_TYPE_METHOD_IN_DECL

A method was declared inside a `type` or `enum` body.

A type's body lists its fields or variants. Methods go in an `impl` block.

## Example

```hew,compile_fail
type Point {
    x: i64;
    fn norm(self) -> i64 { self.x }
}

fn main() {}
```

## How to fix

Move the method into `impl`.

```hew
type Point { x: i64; }

impl Point {
    fn norm(self) -> i64 { self.x }
}

fn main() {
    println(Point { x: 3 }.norm());
}
```
