# E_MAILBOX_REPLY

A one-way submission called a handler that returns a value.

A mailbox reports whether it accepted a message. It has no way to
deliver a handler's reply to the caller. A timer also submits one way.

## Example

```hew,compile_fail
actor Counter { receive fn read() -> i64 { 1 } }

fn main() {
    let counter = spawn Counter;
    let _ = mailbox(counter).read();
}
```

## How to fix

Call the actor handle directly and use the reply.

```hew
actor Counter { receive fn read() -> i64 { 1 } }

fn main() {
    let counter = spawn Counter;
    println(counter.read().expect("read"));
}
```
