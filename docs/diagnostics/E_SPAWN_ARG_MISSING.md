# E_SPAWN_ARG_MISSING

A `spawn` leaves out a field of the actor, or a parameter of its `init`, that
has no other value.

`spawn Actor { name: value }` must supply every state field that has no
initializer and that `init` does not set, or every parameter of `init` when
the actor declares one.

## Example

```hew,compile_fail
actor Counter {
    let start: i64;
    receive fn get() -> i64 { start }
}

fn main() {
    let counter = spawn Counter;
    println(counter.get().expect("get"));
}
```

## How to fix

Supply the missing value, or give the field an initializer in the actor.

```hew
actor Counter {
    let start: i64;
    receive fn get() -> i64 { start }
}

fn main() {
    let counter = spawn Counter { start: 10 };
    println(counter.get().expect("get"));
}
```
