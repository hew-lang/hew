# E_TRAIT_BOUND

A type was used where a trait it does not implement is required.

Generic parameters with bounds (`T: Display`), f-string interpolation,
hashing, comparison and similar operations need the type to implement a
particular trait. If you pass a function where you meant its result, call
it first. For example, with `import std.math;`, `println(math.pi())` prints
the number returned by `math.pi`.

A type that declares every method of a trait, with the same receivers and
signatures, satisfies it without an `impl`. A trait's default methods are
inherited only through an `impl`, so declaring just the required ones is not
enough, and a trait with no required method always needs an `impl`. So does
one whose method the type has only as a built-in, such as `Vec.len`.

The help lists every method the type lacks and every method whose receiver
differs from the trait's, then the `impl` to write. An `impl` does not use the
methods of a plain `impl Type` block, so move the trait's methods into it.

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

A type that wrote a trait's required method in its own `impl` block has to
move it to inherit the trait's defaults. Here `impl Console` became
`impl Logger for Console`:

```hew
trait Logger {
    fn log(self, m: string);
    fn info(self, m: string) { self.log(m) }
}

type Console {}

impl Logger for Console {
    fn log(self, m: string) { println(m) }
}

fn use_it<L: Logger>(l: L) {
    l.log("x");
    l.info("y");
}

fn main() {
    use_it(Console {});
}
```
