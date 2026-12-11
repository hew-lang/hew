# E_TRAIT_IMPL_MISSING_METHOD

An `impl Trait for Type` block leaves out a method the trait requires.

Every method the trait declares without a default body must be implemented.
The message lists the missing methods.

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

Implement each missing method.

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
