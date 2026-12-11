# E_TRAIT_IMPL_EXTRA_METHOD

An `impl Trait for Type` block defines a method the trait does not declare.

A trait implementation may only define the trait's own methods. The message
lists the extra ones.

## Example

```hew,compile_fail
trait Shape {
    fn area(self) -> i64;
}

type Square { side: i64; }

impl Shape for Square {
    fn area(self) -> i64 { self.side * self.side }
    fn perimeter(self) -> i64 { 4 * self.side }
}

fn main() {}
```

## How to fix

Move methods that are not part of the trait into an ordinary `impl Type`
block.

```hew
trait Shape {
    fn area(self) -> i64;
}

type Square { side: i64; }

impl Shape for Square {
    fn area(self) -> i64 { self.side * self.side }
}

impl Square {
    fn perimeter(self) -> i64 { 4 * self.side }
}

fn main() {
    let square = Square { side: 2 };
    println(square.area() + square.perimeter());
}
```
