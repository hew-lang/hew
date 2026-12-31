# E_TRAIT_IMPL_MISSING_METHOD

An `impl Trait for Type` block leaves out a method the trait requires.

Each method the trait declares without a default body must be in the impl or
be one of the type's own methods, from an `impl Type` block. The message lists
the methods that are in neither.

## Example

```hew,compile_fail
trait Shape {
    fn area(self) -> i64;
    fn name(self) -> string;
}

type Square { side: i64; }

impl Shape for Square {
    fn area(self) -> i64 { self.side * self.side }
}

fn main() {}
```

## How to fix

Implement each missing method, in this impl or as the type's own.

```hew
trait Shape {
    fn area(self) -> i64;
    fn name(self) -> string;
}

type Square { side: i64; }

impl Shape for Square {
    fn area(self) -> i64 { self.side * self.side }
    fn name(self) -> string { "square" }
}

fn main() {
    let square = Square { side: 2 };
    println(f"{square.name()}: {square.area()}");
}
```
