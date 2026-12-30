# E_REQUEST_TARGET

A redirected request needs an actor with a matching handler.

The caller still expects the original reply and failure types. Even a
handler with the right name must accept the same parameter types and
produce the same result.

## Example

```hew,compile_fail
actor Counter { receive fn read() -> i64 { 1 } }
actor Backup { receive fn read() -> string { "one" } }

fn main() {
    let counter = policy(spawn Counter, on_full: .Reject);
    match counter.read() {
        .Err(ActorError.Rejected(failure)) => {
            let _ = failure.message.to(spawn Backup);
        }
        _ => {}
    }
}
```

## How to fix

Pass an actor handle to `.to` and match the original handler's name,
parameter types, reply and `fails` clause. Here the backup must return
an `i64`.

```hew
actor Counter { receive fn read() -> i64 { 1 } }
actor Backup { receive fn read() -> i64 { 1 } }

fn main() {
    let counter = policy(spawn Counter, on_full: .Reject);
    match counter.read() {
        .Err(ActorError.Rejected(failure)) => {
            let _ = failure.message.to(spawn Backup);
        }
        _ => {}
    }
}
```
