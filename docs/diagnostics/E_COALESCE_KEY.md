# E_COALESCE_KEY

A mailbox cannot use the selected parameter to combine messages.

A coalescing mailbox can replace a queued one-way message when a newer
one has the same key. A handler that replies or streams values must honour
each call, so it cannot use that key.

## Example

```hew,compile_fail
actor Gauge {
    mailbox { capacity: 1; overflow: coalesce(channel); fallback: drop_new; }

    receive fn update(id: i64, value: i64) {}
}

fn main() {}
```

## How to fix

Name a parameter of a one-way handler in `coalesce`. Each handler
that declares the key must use an integer, `bool` or `string` for it.

```hew
actor Gauge {
    mailbox { capacity: 1; overflow: coalesce(id); fallback: drop_new; }

    receive fn update(id: i64, value: i64) {}
}

fn main() {}
```
