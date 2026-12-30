# E_ACTOR_REQUIRED

This operation needs an actor.

Pass the handle of a concrete actor to `link`, `unlink`, `monitor` or
`Node.publish`. To observe an actor in a supervision tree, pass the
actor's child role. To wait for the tree to stop, use `stopped`. Supply
the actor type in angle brackets when calling `Node.lookup`.

When storing an actor operation as a function value, choose a concrete
actor parameter type or wrap the call in a closure.

For `Children` and `StartKeys`, give one actor type as the type
argument. A supervisor cannot be the member type of a child set.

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
