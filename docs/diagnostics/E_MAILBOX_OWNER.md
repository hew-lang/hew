# E_MAILBOX_OWNER

Only the actor that owns a mailbox can change its limits.

`mailbox.set_capacity(n)` and `mailbox.set_waiters(n)` act on the mailbox
of the current actor. A separate task or a callback cannot change that
mailbox, even if the actor created it.

## Example

```hew,compile_fail
fn main() {
    mailbox.set_capacity(64);
}
```

## How to fix

Move the setter into a receive handler on the owning actor. Other callers
can ask the actor to resize its mailbox through that handler.

```hew
actor Worker {
    receive fn resize(n: i64) {
        mailbox.set_capacity(n);
    }
}

fn main() {
    let worker = spawn Worker;
    worker.resize(64).expect("resize");
    stop(worker);
}
```
