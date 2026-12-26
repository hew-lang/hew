# E_CONFLICTING_IMPL

A trait is implemented more than once for the same type.

Each type has at most one implementation of a trait, so that every call has
one answer. Two `impl` blocks overlap when some type matches both of their
headers, including through generic parameters. A type alias and its target are
one type, so an impl for each of them conflicts.

## Example

```hew,compile_fail
trait Describe {
    fn describe(self) -> string;
}

type Point { x: i64; }

impl Describe for Point {
    fn describe(self) -> string { "a point" }
}

impl Describe for Point {
    fn describe(self) -> string { "another point" }
}

fn main() {}
```

## How to fix

Keep one implementation. For a second behaviour, use a different trait or a
wrapper type.

```hew
trait Describe {
    fn describe(self) -> string;
}

type Point { x: i64; }

impl Describe for Point {
    fn describe(self) -> string { "a point" }
}

fn main() {
    println(Point { x: 1 }.describe());
}
```
