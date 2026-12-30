# E_ACTOR_REQUIRED

A delivery view or peer service needs an actor.

The target of `mailbox` or `policy` must address an actor. For a peer
service, export an actor handle or request an actor or interface type
with `receive_service`.

## Example

```hew,compile_fail
actor Bell { receive fn ring() {} }

fn main() {
    let bell = 1;
    let _ = mailbox(bell).ring();
}
```

## How to fix

Pass the handle returned by `spawn`.

```hew
actor Bell { receive fn ring() {} }

fn main() {
    let bell = spawn Bell;
    let _ = mailbox(bell).ring();
}
```
