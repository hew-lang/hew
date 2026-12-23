# E_TRAIT_BOUND

A type was used where a trait it does not implement is required.

Generic parameters with bounds (`T: Display`), f-string interpolation,
hashing, comparison and similar operations need the type to implement a
particular trait. The message names the type and the missing trait.

A type that declares every method of a trait, with the same receivers and
signatures, satisfies it without an `impl`. A trait's default methods are
inherited only through an `impl`, so declaring just the required ones is not
enough, and a trait with no required method always needs an `impl`.

A record with a field declared as `Generator<Y, R>` cannot satisfy a
`Send` bound. That written type is local-only. A generic field such as
`type Holder<G> { g: G; }` lets the caller preserve the inferred type.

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
