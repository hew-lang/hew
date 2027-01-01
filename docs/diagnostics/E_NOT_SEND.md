# E_NOT_SEND

A value lacks the `Send` guarantee required at a transfer or call.

Tasks and actors run independently. Their messages and forked inputs must
be `Send`. A closure that captures an `Rc<T>` or a borrowed view cannot cross
that boundary. A user-defined opaque handle can move into one actor at
`spawn`, but it cannot satisfy a `Send` bound. A handler whose parameter or reply
can never be sent is reported at its declaration.

## Example

```hew,compile_fail
actor Keeper {
    receive fn keep(value: Rc<i64>) {
        println(value.get());
    }
}

fn main() {
    let keeper = spawn Keeper;
    let _ = keeper.keep(Rc.new(1));
}
```

## How to fix

If a helper forks a callback, declare its parameter as `fn[send]() -> T`.
Check the closure at the call site and capture owned, sendable values.
Use the same qualifier for callbacks stored in a collection or actor field.

A written `Generator<Y, R>` parameter is local-only. Keep the generator
type inferred or make the parameter generic, as in
`fn hand_off<G: Send>(consume g: G)`. The compiler checks the actual frame
at a call to `stream.from_generator`. If that frame holds an `Rc`, consume
the generator locally or capture the underlying value instead.

Send the value itself, or a copy of the data the other side needs, instead of
a shared reference to it.

```hew
actor Keeper {
    receive fn keep(value: i64) {
        println(value);
    }
}

fn main() {
    let keeper = spawn Keeper;
    let _ = keeper.keep(1);
}
```
