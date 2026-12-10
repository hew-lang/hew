# E_ACTOR_FIELD_CONDITIONAL_INIT

An actor's `init` sets a state field on some paths of a branch or loop but not
others.

Every state field must hold a value before the actor handles its first message.
A field assigned in only one arm of an `if`, or only inside a loop, might still
be empty afterwards.

## Example

```hew,compile_fail
actor Gauge {
    let limit: i64;
    init(strict: bool) {
        if strict { limit = 10; }
    }
}

fn main() {}
```

## How to fix

Assign the field in every arm, or once before or after the branch.

```hew
actor Gauge {
    let limit: i64;
    init(strict: bool) {
        limit = if strict { 10 } else { 100 };
    }
    receive fn read() -> i64 { limit }
}

fn main() {
    let gauge = spawn Gauge { strict: true };
    println(gauge.read().expect("read"));
    stop(gauge);
    stopped(gauge);
}
```
