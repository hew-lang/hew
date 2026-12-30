# E_COMPLETION_CYCLE

An actor waits for a call that needs its current turn to finish.

A call on an actor handle waits for the handler to finish, even when it
returns no value. A call to `self` can block the actor forever. The same
problem occurs when a chain of calls leads back to the first handler.

## Example

```hew,compile_fail
actor Bell {
    receive fn start() {
        let _ = self.ring();
    }

    receive fn ring() {}
}

fn main() {}
```

## How to fix

For a one-way message, submit through `mailbox` and handle the delivery
result. The actor can then finish its turn before handling the message.
If you need a value immediately from the same actor, put the work in a
private method and call it directly.

```hew
actor Bell {
    receive fn start() {
        let _ = mailbox(self, on_full: .Reject).ring();
    }

    receive fn ring() {}
}

fn main() {}
```
