# E_DUPLEX_NON_SEND

A value that cannot cross between actors was used as a lambda actor's message,
reply or capture.

Each actor runs independently, so everything that passes into or out of one
must be `Send`: safe to hand to another actor. Shared, reference-counted values
such as `Rc<T>` are not, because two actors could then update the count at the
same time. The rule covers a lambda actor's message and reply types and the
values its body captures.

## Example

```hew,compile_fail
fn main() {
    let worker = actor |msg: Rc<i64>| {
        println(msg.strong_count());
    };
}
```

## How to fix

Send plain values, or values of types that are `Send`, and build any shared
structure inside the actor.

```hew
fn main() {
    let worker = actor |msg: i64| {
        println(msg);
    };
    worker(42).expect("send");
}
```
