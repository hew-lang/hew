# E_LAMBDA_SELF_ESCAPE

A lambda actor's reply type is an actor handle.

A lambda actor cannot reply with an actor handle. A handle created inside the
actor would escape the actor that owns it.

## Example

```hew,compile_fail
fn main() {
    let outer = actor |n: i64| -> actor(i64) {
        actor |m: i64| { println(m); }
    };
}
```

## How to fix

Create the lambda actor in an ordinary function and return the handle from
there, or give the lambda actor no reply type.

```hew
fn make_printer() -> actor(i64) {
    actor |m: i64| { println(m); }
}

fn main() {
    let printer = make_printer();
    printer(21).expect("send");
}
```
