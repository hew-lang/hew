# E_LIMIT_LAMBDA_ACTOR_CALL

The compiler cannot yet compile a call to a lambda actor from its own body.

The name resolves to the actor's handle, but the compiler has no way to
make that handle available for a recursive call inside the generated handler.

## Example

```hew,compile_fail
fn main() {
    let countdown = actor |n: i64| {
        if n > 0 {
            countdown(n - 1).expect("send");
        }
    };
    countdown(3).expect("send");
}
```

## How to fix

Use a named actor and send the next message through `mailbox(self)`.
The [named countdown example](E_RECURSIVE_LAMBDA_ACTOR.md) shows how to
send without waiting for a reply from the current actor.
