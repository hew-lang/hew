# E_IMPL_PARAM_NAME_MISMATCH

An `impl` method renamed a parameter that the trait declares.

Arguments can be passed by name, as in `shape.scaled(factor: 3)`. For a call to
bind the same way through the trait and through the concrete type, an
implementation keeps the parameter names its trait declares.

## Example

```hew,compile_fail
trait Shape {
    fn scaled(self, factor: i64) -> i64;
}

type Square { side: i64; }

impl Shape for Square {
    fn scaled(self, ratio: i64) -> i64 {
        self.side * ratio
    }
}

fn main() {}
```

## How to fix

Use the trait's parameter names in the implementation.

```hew
trait Shape {
    fn scaled(self, factor: i64) -> i64;
}

type Square { side: i64; }

impl Shape for Square {
    fn scaled(self, factor: i64) -> i64 {
        self.side * factor
    }
}

fn main() {
    println(Square { side: 2 }.scaled(factor: 3));
}
```
