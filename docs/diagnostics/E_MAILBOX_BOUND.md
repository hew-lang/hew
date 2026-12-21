# E_MAILBOX_BOUND

A mailbox declaration has a bound outside its allowed range.

Capacity must be from 1 to 2,147,483,647. The waiter limit can be zero
through 2,147,483,647. The compiler checks constant expressions, and
`spawn` fails before initialization if a construction value is invalid.

## Example

```hew,compile_fail
const SLOTS: i64 = 4;

actor Worker {
    mailbox SLOTS - 4;
    receive fn work() {}
}

fn main() {}
```

## How to fix

Keep at least one queue slot. To refuse a call that would have to wait
for admission, set the waiter limit to zero.

```hew
actor Worker {
    mailbox { capacity: 1; waiters: 0; }
    receive fn work() {}
}

fn main() {}
```

When resizing a running actor, handle `MailboxError.InvalidLimit(detail)`
in the setter's result. A failed update leaves both limits unchanged.
