# E_MACHINE_DECLARATION

A `machine` declaration breaks one of the rules for state machines.

A state machine's transitions are checked when it is declared. Each
transition must produce its target state on every path, `break` and
`continue` may only target loops inside the same body, guards and evaluators
must have no side effects, and the state hierarchy must be well formed. The
message names the rule that was broken.

## Example

A transition to `Busy` must build a `Busy` value. Here `{ n }` is a block
that yields `n`, not a `Busy` payload:

```hew,compile_fail
machine Counter {
    events {
        Go;
    }
    state Idle { n: i64; }
    state Busy { n: i64; }
    on Go: Idle => Busy { n }
    on Go: Busy => Idle { n: 0 }
}

fn main() {}
```

## How to fix

Follow the rule the message names. Here, write the payload with its field
name, reading the old value from `state`.

```hew
machine Counter {
    events {
        Go;
    }
    state Idle { n: i64; }
    state Busy { n: i64; }
    on Go: Idle => Busy { n: state.n }
    on Go: Busy => Idle { n: 0 }
}

fn main() {}
```
