# E_ACTOR_CONTEXT_REQUIRED

`link` or `monitor` was called from `main`, which cannot receive the
notifications they send.

`monitor(actor)` asks for a message when the actor stops, and `link(actor)`
ties two actors' lifetimes together. Both deliver their notice to the calling
actor's mailbox. `main` is not an actor and has no mailbox, so the notice would
never be read.

## Example

```hew,compile_fail
actor Child { receive fn ping() {} }

fn main() {
    let child = spawn Child;
    let _ = monitor(child);
}
```

## How to fix

Call `monitor` or `link` from inside an actor that handles the notice, or put
the child under a `supervisor`. To wait in `main` until an actor has stopped,
use `stopped(actor)`.

```hew
actor Child { receive fn ping() {} }

fn main() {
    let child = spawn Child;
    stop(child);
    stopped(child);
    println("child stopped");
}
```
