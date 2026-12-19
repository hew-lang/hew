# E_INTERCEPT_WAIT

An interceptor may wait only through `call.proceed()`.

An actor or supervisor interceptor runs inside the receiving actor's turn.
A wait in the interceptor delays every handler it covers. The compiler checks
each operation, including calls through helpers and callbacks, iteration and
cleanup.

## Example

```hew,compile_fail
actor Store {
    #[intercept]
    fn guard(call: Call<Self>) -> Outcome<Self> {
        sleep(1ms);
        call.proceed()
    }

    receive fn read() -> string { "stored value" }
}

fn main() {}
```

## How to fix

Move the wait into the handler. If the guard needs a policy decision, keep
the policy in actor state and update it by message. To submit a one-way
notification without waiting for room, use
`mailbox(target, on_full: .Reject).record(x)` and handle its result. A call
through `policy(target, on_full: .Reject)` still waits for the reply.
