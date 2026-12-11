# E_TRAIT_BOUND

A type was used where a trait it does not implement is required.

Generic parameters with bounds (`T: Display`), f-string interpolation,
hashing, comparison and similar operations need the type to implement a
particular trait. The message names the type and the missing trait.

## Example

```hew,compile_fail
trait Describe { fn describe(self) -> string; }

type Point { x: i64; }

fn show<T: Describe>(value: T) {
    println(value.describe());
}

fn main() {
    show(Point { x: 1 });
}
```

## How to fix

Implement the trait for the type, or pass a type that already implements it.

```hew
trait Describe { fn describe(self) -> string; }

type Point { x: i64; }

impl Describe for Point {
    fn describe(self) -> string { f"point at {self.x}" }
}

fn show<T: Describe>(value: T) {
    println(value.describe());
}

fn main() {
    show(Point { x: 1 });
}
```
