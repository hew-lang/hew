# E_MACHINE_REDUNDANT_TARGET

A machine transition body repeats the target state already named in its head.

The head `on Toggle: Off => On` already says the transition produces `On`. The
body carries only what the head cannot: nothing for a state without fields, or
the field list for a state with fields.

## Example

```hew,compile_fail
machine Light {
    events { Toggle; }
    state Off;
    state On;
    on Toggle: Off => On { On }
    on Toggle: On => Off;
}

fn main() {}
```

## How to fix

Drop the body for a state without fields (`=> On;`). For a state with fields,
write only the field list: `=> Counting { hits: 1 }`.

```hew
machine Light {
    events { Toggle; }
    state Off;
    state On;
    on Toggle: Off => On;
    on Toggle: On => Off;
}

fn main() {
    var light: Light = .Off;
    _ = light.step(.Toggle).expect("step");
    println(light.state_name());
}
```
