# E_INVALID_DURATION

A constant `duration` operand is invalid for a scope deadline, select timeout or actor timer.

`scope within d` and `#[every(d)]` require a positive duration (`d > 0ns`). `select { after d => ... }`
and `mailbox(self, after: d, overdue: o)` require non-negative durations
(`>= 0ns`). When the operand evaluates to an invalid constant duration, the
compiler refuses it rather than silently clamping or immediately expiring at
run time.

## Example

```hew,compile_fail
fn main() {
    let _ = scope within 0s {
        42
    } handle _ {
        0
    };
}
```

## How to fix

Supply a positive duration for `scope within` and `#[every]`, and a non-negative duration for
`select { after }` and `mailbox(self, after:, overdue:)`.

```hew
fn main() {
    let _ = scope within 50ms {
        42
    } handle _ {
        0
    };
}
```
