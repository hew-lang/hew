# E_SENDER_ADMISSION

A sender can only choose `on_full: .Reject`.

The destination decides what happens to a one-way submission when its mailbox
is full. A sender can refuse to wait for capacity. The `on_full` option
requires the literal `.Reject`, even if a variable holds that value.

## Example

```hew,compile_fail
actor Gauge {
    mailbox { capacity: 1; overflow: fail; }
    receive fn set(reading: i64) {}
}

fn main() {
    let gauge = spawn Gauge;
    let _ = mailbox(gauge, on_full: .Wait).set(7);
}
```

## How to fix

Omit `on_full` to use the mailbox declaration. To wait for admission on a
completion call, call the actor handle directly. If no more callers can wait,
that call releases its arguments and returns `ActorError.Full`. To get the
request back and retry it, call through `policy(target, on_full: .Reject)` or
submit through `mailbox(target)`. They refuse instead of waiting and return
`ActorError.Rejected` with `SendError.Full` and the request.
In explicit mailbox types, replace `WaitSend` or `DropNewestSend` with
`DeclaredSend` for the declared policy or `RejectSend` to refuse when
admission would wait.

To treat a full mailbox as a successful discard, apply `shed` to the submission
result. A dead destination still returns an error.

```hew
actor Gauge {
    mailbox 1;
    receive fn set(reading: i64) {}
}

fn main() {
    let gauge = spawn Gauge;
    let delivery = shed(mailbox(gauge, on_full: .Reject).set(7)).expect("submit");
    println(delivery);
}
```
