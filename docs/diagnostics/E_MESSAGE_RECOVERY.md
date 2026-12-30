# E_MESSAGE_RECOVERY

A returned message or request was resubmitted with an invalid call.

When an actor rejects a delivery, the returned message already contains
the arguments. Only two operations can resubmit it, and each consumes it.

## Example

```hew,compile_fail
actor Bell { receive fn ring() {} }

fn main() {
    let sender = mailbox(spawn Bell, on_full: .Reject);
    match sender.ring() {
        .Err(ActorError.Rejected(failure)) => {
            let _ = failure.message.again();
        }
        _ => {}
    }
}
```

## How to fix

Use `.retry()` for the original destination or `.to(other)` for a compatible
destination. Pass the new destination as a single positional argument.

```hew
actor Bell { receive fn ring() {} }

fn main() {
    let sender = mailbox(spawn Bell, on_full: .Reject);
    match sender.ring() {
        .Err(ActorError.Rejected(failure)) => {
            let _ = failure.message.retry();
        }
        _ => {}
    }
}
```
