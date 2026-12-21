# E_TRACE_CONTEXT

Trace contexts are read-only and their identifiers are opaque.

A supervisor or actor interceptor gets the sender's identifiers from
`call.trace()`. You cannot construct or change a `TraceContext`, construct
a `TraceId` or `SpanId`, or inspect an identifier's storage.

## Example

```hew,compile_fail
fn change(var incoming: TraceContext) {
    incoming.span_id = incoming.parent_span_id;
}

fn main() {}
```

## How to fix

Copy the identifier you need before consuming the call. Compare identifiers
directly or print them with `Display`. A trace ID prints as 32 lowercase
hexadecimal digits and a span ID prints as 16.

```hew
actor Store {
    #[intercept]
    fn guard(call: Call<Self>) -> Outcome<Self> {
        let span = call.trace().span_id;
        let result = call.proceed();
        println(f"finished span {span}");
        result
    }

    receive fn read() -> i64 { 42 }
}

fn main() {
    let store = spawn Store;
    assert(store.read().expect("read") == 42);
    stop(store);
    stopped(store);
}
```
