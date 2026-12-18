# E_DYN_NOT_SEND

An actor message or reply contains a trait object without a `Send` guarantee.

A plain `dyn Trait` can hold an actor-local value. The `Send` bound makes the
compiler check each concrete value before putting it in the box.

## Example

```hew,compile_fail
trait Shape { fn area(self) -> i64; }
actor Canvas {
    receive fn draw(shape: dyn Shape) {}
}
fn main() {}
```

## How to fix

Use `dyn (Shape + Send)` to transfer the box to the receiving actor. To keep
a copy after sending, use `dyn (Shape + Clone + Send)`. Each implementor
must satisfy both predicates. A concrete type or an enum also works when the
possible message types are known.

```hew
trait Shape { fn area(self) -> i64; }
type Square { side: i64; }
impl Shape for Square {
    fn area(self) -> i64 { self.side * self.side }
}

actor Canvas {
    receive fn draw(shape: dyn (Shape + Send)) {
        println(shape.area());
    }
}

fn main() {
    let canvas = spawn Canvas;
    let shape: dyn (Shape + Send) = Square { side: 3 };
    canvas.draw(shape).expect("draw");
    stop(canvas);
    stopped(canvas);
}
```
