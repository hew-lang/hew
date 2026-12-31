# E_TRAIT_BOUND

A type was used where a trait it does not implement is required.

Generic parameters with bounds (`T: Display`), f-string interpolation,
hashing, comparison and similar operations need the type to implement a
particular trait. If you pass a function where you meant its result, call
it first. For example, with `import std.math;`, `println(math.pi())` prints
the number returned by `math.pi`.

A type meets a trait only through an `impl Trait for Type`, even when it has
methods of the right names. The impl uses the type's own methods for those it
leaves out, so the help is often one line: `impl Trait for Type {}`. When the
type and the trait are in the same file, `hew fix` writes it. Otherwise the help
names the methods that the impl has to add.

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

A type that already has the trait's required methods needs only the line that
declares the trait. Methods with a default come along:

```hew
trait Logger {
    fn log(self, m: string);
    fn info(self, m: string) { self.log(m) }
}

type Console {}

impl Console {
    fn log(self, m: string) { println(m) }
}

impl Logger for Console {}

fn use_it<L: Logger>(l: L) {
    l.log("x");
    l.info("y");
}

fn main() {
    use_it(Console {});
}
```
