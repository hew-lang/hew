# E_NOT_SEND

A value that cannot be shared safely was passed to another actor or task.

Tasks and actors run independently. Their messages and forked inputs must
be `Send`. A closure that captures an `Rc<T>` or a borrowed view cannot cross
that boundary. A user-defined opaque handle can move into one actor at
`spawn`, but it cannot satisfy a `Send` bound.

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
