# E_ACTOR_FIELD_UNINITIALIZED

An actor's `init` can finish, or call a method, before every state field has a
value.

`init` must give every field it is responsible for a value on every path,
including early `return`s, and before it calls the actor's own methods, which
may read any field.

## Example

```hew,compile_fail
actor Gauge {
    let limit: i64;
    init(strict: bool) {
        if strict { return; }
        limit = 10;
    }
}

fn main() {}
```

## How to fix

Assign the field before the early exit or method call.

```hew
actor Gauge {
    let limit: i64;
    init(strict: bool) {
        limit = 10;
        if strict { return; }
    }
    receive fn read() -> i64 { limit }
}

fn main() {
    let gauge = spawn Gauge { strict: false };
    println(gauge.read().expect("read"));
    stop(gauge);
    stopped(gauge);
}
```
