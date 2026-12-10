# E_EVENT_HEAD_PARENS

A machine transition bound its event's fields in parentheses.

Event fields are named, so a transition head binds them in braces, like a
record pattern: `on Open { by }: Closed => Opened { ... }`.

## Example

```hew,compile_fail
machine Door {
    events { Open { by: string; } }
    state Closed;
    state Opened;
    on Open(by): Closed -> Opened;
}

fn main() {}
```

## How to fix

Bind the event's fields in braces. The [state machines
guide](https://docs.hew.sh/language.machines) shows the full transition syntax.
