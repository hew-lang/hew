# E_LAMBDA_ACTOR_SEND

A lambda actor handle was called with `.send(msg)`.

## Example

```hew,compile_fail
fn main() {
    let worker = actor |msg: i64| { println(msg); };
    let _ = worker.send(42);
}
```

## How to fix

Call `worker(42)` to wait for completion. For one-way submission to a
unit-returning lambda, use `mailbox(worker)(42)`.
