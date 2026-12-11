# E_LINEAR_NOT_RECORD

`#[linear]` is applied to something other than a record type.

A linear type is a record whose abandonment action receives its fields. An
enum or an `#[opaque]` handle has no such fields to hand over.

## Example

```hew,compile_fail
#[linear]
enum Step {
    Open;
    Closed;
}

fn main() {}
```

## How to fix

Hold the enum in a linear record.

```hew
enum Step {
    Open;
    Closed;
}

#[linear]
type Flow { step: Step; }

impl Flow {
    #[on(abandon)]
    fn discard(consume self) {}
}

fn main() {
    abandon(Flow { step: Step.Open });
}
```
