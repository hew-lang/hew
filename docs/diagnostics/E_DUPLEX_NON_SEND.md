# E_DUPLEX_NON_SEND

An actor message, reply, stream item or capture lacks a `Send` guarantee.

Each actor runs independently, so everything that passes into or out of one
must be `Send`: safe to hand to another actor. Shared, reference-counted values
such as `Rc<T>` are not, because two actors could then update the count at the
same time. A written `Generator<Y, R>` reply or stream item is local-only,
even if the generator returned by the handler captures only integers.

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
structure inside the actor. To produce a sequence for the caller, use a
`receive gen fn` that yields sendable items.

```hew
fn main() {
    let worker = actor |msg: i64| {
        println(msg);
    };
    worker(42).expect("send");
}
```
