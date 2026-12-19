# E_INTERCEPT_ESCAPE

An interceptor's `Call` or `Outcome` was kept beyond the interceptor.

An `#[intercept]` method receives one `Call` for one delivery and must turn it
into an `Outcome` with `proceed()` or `refuse(reason)`, exactly once. To make
that certain, neither value can be stored in a field, collection, closure or
message, or returned from anywhere but the interceptor.

## Example

```hew,compile_fail
type Saved {
    call: Call<Store>;
}

actor Store {
    #[intercept]
    fn guard(call: Call<Self>) -> Outcome<Self> {
        call.proceed()
    }

    receive fn read() -> string { "stored value" }
}

fn main() {}
```

## How to fix

Use the `Call` inside the interceptor and return its `Outcome`. Store plain
data taken from it, such as `call.handler_name()` or `call.trace().span_id`,
if you need a record. Read the identifier before `proceed()` consumes the call.

```hew
actor Store {
    #[intercept]
    fn guard(call: Call<Self>) -> Outcome<Self> {
        println(f"handling {call.handler_name()}");
        call.proceed()
    }

    receive fn read() -> string { "stored value" }
}

fn main() {
    let store = spawn Store;
    println(store.read().expect("read"));
}
```
