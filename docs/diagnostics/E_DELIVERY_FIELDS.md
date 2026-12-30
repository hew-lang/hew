# E_DELIVERY_FIELDS

Code tried to read or construct the fields of a message or delivery view.

A view keeps its destination and delivery policy together. A returned
message also carries the arguments for the original handler. Their fields
are private to the delivery protocol.

## Example

```hew,compile_fail
actor Bell { receive fn ring() {} }

fn main() {
    let sender = mailbox(spawn Bell);
    let _ = sender.target;
}
```

## How to fix

Create a view with `mailbox` or `policy` and call the handler through it.
For a returned message, use `.retry()` or `.to(actor)` to submit it again.

```hew
actor Bell { receive fn ring() {} }

fn main() {
    let sender = mailbox(spawn Bell);
    let _ = sender.ring();
}
```
