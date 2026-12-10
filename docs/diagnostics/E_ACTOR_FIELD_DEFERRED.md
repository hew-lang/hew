# E_ACTOR_FIELD_DEFERRED

`spawn` set a state field that the actor's `init` sets itself.

When an actor has an `init`, `spawn` passes `init`'s parameters, and `init`
assigns the fields it is responsible for. Setting such a field in `spawn` as
well would give it two values.

## Example

```hew,compile_fail
actor Gauge {
    let limit: i64;
    init(strict: bool) {
        limit = if strict { 10 } else { 100 };
    }
}

fn main() {
    let gauge = spawn Gauge { strict: true, limit: 5 };
}
```

## How to fix

Pass only `init`'s parameters, or add a parameter to `init` for the value.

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
