# E_DYN_NOT_SEND

A trait object (`dyn Trait`) was used in an actor message.

A `dyn Trait` value can hold any type that implements the trait, including
types that are not `Send`, so it cannot be passed between actors.

## Example

```hew,compile_fail
trait Shape { fn area(self) -> i64; }
actor Canvas {
    receive fn draw(shape: dyn Shape) {}
}
fn main() {}
```

## How to fix

Use a concrete type in the message, or an enum that lists the shapes the actor
accepts.

```hew
type Square { side: i64; }

actor Canvas {
    receive fn draw(shape: Square) {
        println(shape.side * shape.side);
    }
}

fn main() {
    let canvas = spawn Canvas;
    canvas.draw(Square { side: 3 }).expect("draw");
    stop(canvas);
    stopped(canvas);
}
```
